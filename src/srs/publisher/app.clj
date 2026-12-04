(ns srs.publisher.app
  "Production Pure Clojure Zero-FFmpeg RTMP Publisher CLI.
   Supports:
     1. Screen capture -> Media Foundation H.264 -> Async Whole-GOP Sender + DBR (LogDescend/LadderAscend + Force-IDR) -> RTMP:
        clojure -M:publish --source screen --url rtmp://127.0.0.1:19350/live/screen --width 1280 --height 720 --fps 30
     2. Local .flv file or live HTTP(S)-FLV -> RTMP relay (zero re-encoding):
        clojure -M:publish --source sample.flv --loop --url rtmp://127.0.0.1:19350/live/vod"
  (:require [clojure.string :as str]
            [srs.gaming.win-input :as win-input]
            [srs.gaming.ws-server :as gaming-ws]
            [srs.moq.client :as moq-client]
            [srs.player.mf-decoder :as mf]
            [srs.publisher.dbr :as dbr]
            [srs.publisher.dxgi-capture :as dxgi]
            [srs.publisher.flv-relay :as flv-relay]
            [srs.publisher.mf-encoder :as enc]
            [srs.publisher.mf-hw-encoder :as hw-enc]
            [srs.publisher.nvenc :as nvenc]
            [srs.publisher.repl :as pub-repl]
            [srs.publisher.screen :as screen]
            [srs.publisher.sender :as sender]
            [srs.publisher.throttle-proxy :as throttle-proxy]
            [srs.rtmp.client :as rtmp]
            [srs.rtmp.protocol :as proto]
            [srs.rtmp.quic-client :as rtmp-quic]
            [srs.srt.client :as srt-client])
  (:import [java.lang.foreign Arena])
  (:gen-class))

(set! *warn-on-reflection* true)

(defn parse-args
  [args]
  (loop [cfg {:source      "screen"
              :url         "rtmp://127.0.0.1:19350/live/screen"
              :width       1280
              :height      720
              :fps         30
              :bitrate     2000000
              :min-bitrate 400000
              :dbr?          true
              :dbr-mode      :hybrid
              :zero-copy?    false
              :gaming-port   nil
              :nrepl-port    17889
              :throttle-kbps nil
              :loop?         false
              :max-frames    nil}
         xs  args]
    (if (empty? xs)
      cfg
      (let [[flag & more] xs]
        (case flag
          "--source"        (recur (assoc cfg :source (first more)) (rest more))
          "--url"           (recur (assoc cfg :url (first more)) (rest more))
          "--width"         (recur (assoc cfg :width (parse-long (first more))) (rest more))
          "--height"        (recur (assoc cfg :height (parse-long (first more))) (rest more))
          "--fps"           (recur (assoc cfg :fps (parse-long (first more))) (rest more))
          "--bitrate"       (recur (assoc cfg :bitrate (parse-long (first more))) (rest more))
          "--bitrate-kbps"  (recur (assoc cfg :bitrate (* 1000 (parse-long (first more)))) (rest more))
          "--min-bitrate"   (recur (assoc cfg :min-bitrate (parse-long (first more))) (rest more))
          "--dbr"           (let [m (keyword (first more))]
                              (recur (assoc cfg :dbr-mode m :dbr? (not= m :off)) (rest more)))
          "--zero-copy"     (recur (assoc cfg :zero-copy? true) more)
          "--nvenc"         (recur (assoc cfg :zero-copy? true) more)
          "--cloud-gaming"  (recur (assoc cfg :zero-copy? true :gaming-port (or (:gaming-port cfg) 19900)) more)
          "--gaming-port"   (recur (assoc cfg :gaming-port (parse-long (first more))) (rest more))
          "--nrepl-port"    (recur (assoc cfg :nrepl-port (parse-long (first more))) (rest more))
          "--throttle-kbps" (recur (assoc cfg :throttle-kbps (parse-long (first more))) (rest more))
          "--no-dbr"        (recur (assoc cfg :dbr? false :dbr-mode :off) more)
          "--loop"          (recur (assoc cfg :loop? true) more)
          "--max-frames"    (recur (assoc cfg :max-frames (parse-long (first more))) (rest more))
          (recur cfg more))))))

(defn publish-screen!
  "Capture Windows desktop via GDI, encode to H.264 via Media Foundation MFT, and publish over RTMP
   using a decoupled Async Whole-GOP Sender + DBR (Logarithmic Descend / Ladder Ascend) + Force-IDR."
  [{:keys [url width height fps bitrate min-bitrate dbr? dbr-mode zero-copy? gaming-port nrepl-port throttle-kbps max-frames] :as cfg} running?]
  (let [w-l       (long width)
        h-l       (long height)
        fps-l     (long fps)
        br-l      (long bitrate)
        min-br-l  (long min-bitrate)
        strat     (if dbr? (or dbr-mode :hybrid) :off)
        frame-ms  (quot 1000 (max 1 fps-l))
        nrepl-srv (pub-repl/start-nrepl! nrepl-port)
        is-srt?   (str/starts-with? (str url) "srt://")
        is-moq?   (str/starts-with? (str url) "moq://")
        is-rtmpq? (or (str/starts-with? (str url) "rtmpq://")
                      (str/starts-with? (str url) "quic://"))
        is-quic?  (or is-moq? is-rtmpq?)
        t-proxy   (when (and (not is-srt?) (not is-quic?) throttle-kbps (pos? (long throttle-kbps)))
                    (let [u (rtmp/parse-rtmp-url url)
                          p (throttle-proxy/start-proxy! 0 (:host u) (:port u) (* (long throttle-kbps) 1000))]
                      (println (format "[THROTTLE] Built-in TCP weak-network proxy active (initial=%d kbps; tune via nREPL (srs.publisher.repl/throttle! bps))"
                                       (long throttle-kbps)))
                      p))
        conn-url  (if t-proxy
                    (let [u (rtmp/parse-rtmp-url url)]
                      (str "rtmp://127.0.0.1:" (:port t-proxy) "/" (:app u) "/" (:stream-key u)))
                    url)
        client    (cond
                    is-srt?   (srt-client/connect-publish! conn-url)
                    is-moq?   (moq-client/connect-publish! conn-url)
                    is-rtmpq? (rtmp-quic/connect-publish! conn-url)
                    :else     (rtmp/connect-publish! conn-url))]
    (with-open [arena (Arena/ofShared)]
      (let [mf-ctx   (mf/init-mf! arena)
            gpu-pipe (when zero-copy?
                       (dxgi/create-gpu-pipeline! arena {:out-w w-l :out-h h-l :fps fps-l :enable-dupl? true}))
            capturer (when-not zero-copy?
                       (screen/create-screen-capturer! arena w-l h-l))
            encoder  (if zero-copy?
                       (try
                         (nvenc/create-nvenc-encoder! arena (:device gpu-pipe) (:nv12-tex gpu-pipe) w-l h-l fps-l br-l)
                         (catch Exception _
                           (hw-enc/create-hw-h264-encoder! mf-ctx (:device gpu-pipe) w-l h-l fps-l br-l)))
                       (enc/create-h264-encoder! mf-ctx w-l h-l fps-l br-l))
            nvenc?   (= :nvenc (:backend encoder))
            set-br!  (fn [b] (cond
                               nvenc?     (nvenc/set-bitrate! encoder b)
                               zero-copy? (hw-enc/set-bitrate! encoder b)
                               :else      (enc/set-bitrate! encoder b)))
            force-k! (fn [] (cond
                              nvenc?     (nvenc/force-keyframe! encoder)
                              zero-copy? (hw-enc/force-keyframe! encoder)
                              :else      (enc/force-keyframe! encoder)))
            dbr-atom (atom (dbr/create-controller {:strategy            strat
                                                   :min-bitrate         min-br-l
                                                   :max-bitrate         br-l
                                                   :descend-keep-ratio  (if is-quic? 0.78 0.60)
                                                   :descend-cooldown-ms (if is-quic? 1200 2000)
                                                   :ascend-interval-ms  (if is-quic? 2500 4000)}))
            async-tx (sender/start-async-sender!
                      client
                      {:max-frames          (max 30 (* 2 fps-l))
                       :max-bytes           (* 1024 1024)
                       :congestion-queue-ms (if is-quic? 180 300)
                       :congestion-send-ms  (if is-quic? 60 100)
                       :on-need-keyframe!   (fn []
                                              (force-k!)
                                              (pub-repl/record-event! {:type :whole-gop-drop})
                                              (println "[Whole-GOP] Dropped stale GOP -> forced fresh IDR keyframe (0 artifacts)"))})
            _        (pub-repl/attach! {:dbr-atom dbr-atom :async-tx async-tx :encoder encoder
                                        :config cfg :throttle-proxy t-proxy})
            gaming-srv (when (and gaming-port (pos? (long gaming-port)))
                         (let [inj (win-input/create-injector arena)
                               srv (gaming-ws/start-server!
                                    gaming-port
                                    {:on-input   (fn [ev] (win-input/inject-event! inj ev))
                                     :on-idr     (fn []
                                                   (force-k!)
                                                   (println "[CloudGaming] Client requested Instant Force-IDR!"))
                                     :on-bitrate (fn [kbps]
                                                   (let [bps (* (long kbps) 1000)]
                                                     (when (set-br! bps)
                                                       (println (format "[CloudGaming] Client set live bitrate -> %d kbps" (long kbps))))))})]
                           (println (format "[CloudGaming] Moonlight-style Input/Control WS on ws://0.0.0.0:%d -> open http://127.0.0.1:19850/play.html"
                                            (:port srv)))
                           srv))
            sent-seq (volatile! false)
            last-log (volatile! (System/currentTimeMillis))
            start-ns (System/nanoTime)]
        (println (str "Screen Publisher started -> " url))
        (println (str "  Desktop: " (if zero-copy? (:src-w gpu-pipe) (:src-w capturer))
                      "x" (if zero-copy? (:src-h gpu-pipe) (:src-h capturer))
                      " -> Output: " w-l "x" h-l "@" fps-l "fps"
                      " (" (quot min-br-l 1000) "~" (quot br-l 1000) " kbps"
                      (when dbr? (str ", DBR=" (name strat) "+WholeGOP+ForceIDR"))
                      (cond
                        nvenc?     ", Direct NVENC (nvEncodeAPI64.dll) GPU-to-GPU Zero-Copy!"
                        zero-copy? ", GPU-to-GPU Zero-Copy DXGI+D3D11+HW-H264!"
                        :else      ", GDI+MediaFoundation H.264")
                      ", Zero-FFmpeg)"))
        (when (and (not is-srt?) (not is-moq?))
          (rtmp/send-metadata! client
                               {"width"         (double w-l)
                                "height"        (double h-l)
                                "framerate"     (double fps-l)
                                "videodatarate" (double (quot br-l 1000))
                                "videocodecid"  7.0
                                "encoder"       "srs-clj MediaFoundation H.264"}))
        (try
          (let [encoded-total
                (loop [idx 0 encoded 0]
                  (if (or (not @running?)
                          (some? (:error (sender/telemetry async-tx)))
                          (and max-frames (>= encoded (long max-frames))))
                    encoded
                    (let [target-ms (* idx frame-ms)
                          aus       (cond
                                      nvenc?
                                      (do (dxgi/capture-gpu-nv12! gpu-pipe 16)
                                          (nvenc/encode-registered-frame! encoder target-ms))

                                      zero-copy?
                                      (let [nv12-tex (dxgi/capture-gpu-nv12! gpu-pipe 16)]
                                        (hw-enc/encode-gpu-texture! encoder nv12-tex target-ms))

                                      :else
                                      (let [nv12 (screen/capture-nv12! capturer)]
                                        (enc/encode-nv12-frame! encoder nv12 target-ms)))
                          new-enc
                          (reduce
                           (fn [acc ^bytes annex-b]
                             (let [{:keys [seq-hdr frame keyframe?]} (enc/annex-b->flv-avc annex-b)]
                               (when (and seq-hdr (not @sent-seq))
                                 (sender/enqueue! async-tx {:message-type-id proto/msg-video
                                                            :timestamp       0
                                                            :payload         seq-hdr
                                                            :seq-hdr?        true})
                                 (vreset! sent-seq true))
                               (if frame
                                 (do
                                   (sender/enqueue! async-tx {:message-type-id proto/msg-video
                                                              :timestamp       target-ms
                                                              :payload         frame
                                                              :keyframe?       keyframe?
                                                              :video?          true})
                                   (inc acc))
                                 acc)))
                           encoded
                           aus)
                          now-ms    (System/currentTimeMillis)
                          tel       (sender/telemetry async-tx)]
                      ;; Dynamic Bitrate decision driven by real async send queue telemetry
                      (when (pos? (count aus))
                        (let [{:keys [state action bitrate prev-bitrate]}
                              (dbr/step @dbr-atom now-ms {:congested? (:congested? tel)
                                                          :send-ms    (:last-send-ms tel)})]
                          (reset! dbr-atom state)
                          (when (not= action :hold)
                            (let [ok? (set-br! bitrate)]
                              (when (= action :descend)
                                (force-k!))
                              (pub-repl/record-event! {:type     action
                                                       :strategy (:strategy state)
                                                       :from     (quot prev-bitrate 1000)
                                                       :to       (quot bitrate 1000)})
                              (println (format "[DBR:%s] %s: %d kbps -> %d kbps (q=%d/%dms, tx=%d kbps, dropGOP=%d, applied=%s)"
                                               (name (:strategy state))
                                               (if (= action :descend) "Descend" "Ascend")
                                               (quot prev-bitrate 1000) (quot bitrate 1000)
                                               (:queue-frames tel) (:queue-age-ms tel)
                                               (:tx-kbps tel) (:dropped-gops tel) ok?))))))
                      (when (>= (- now-ms ^long @last-log) 2000)
                        (vreset! last-log now-ms)
                        (let [qs (when-let [f (:quic-stats client)] (f))]
                          (println (str (format "[STAT:%s] target=%d kbps | tx=%d kbps | q=%df (%dms) | sent=%d | dropGOP=%d"
                                                (name (:strategy @dbr-atom))
                                                (quot (long (:current-bitrate @dbr-atom)) 1000)
                                                (:tx-kbps tel) (:queue-frames tel) (:queue-age-ms tel)
                                                (:sent-frames tel) (:dropped-gops tel))
                                        (when qs
                                          (format " | QUIC rtt=%dms lost=%d"
                                                  (long (:smoothed-rtt-ms qs)) (long (:packets-lost qs))))))))
                      (let [elapsed-ms (quot (- (System/nanoTime) start-ns) 1000000)
                            next-ms    (* (inc idx) frame-ms)
                            sleep-ms   (- next-ms elapsed-ms)]
                        (when (pos? sleep-ms)
                          (Thread/sleep sleep-ms))
                        (recur (inc idx) (long new-enc))))))
                _         (sender/stop! async-tx)
                final-tel (sender/telemetry async-tx)
                elapsed-s (/ (- (System/nanoTime) start-ns) 1e9)]
            (println (format "Screen Publisher exited cleanly. Encoded=%d Sent=%d DropGOP=%d in %.2fs (final=%d kbps, descents=%d, ascends=%d)."
                             encoded-total (:sent-frames final-tel) (:dropped-gops final-tel)
                             elapsed-s
                             (quot (long (:current-bitrate @dbr-atom)) 1000)
                             (:descend-count @dbr-atom) (:ascend-count @dbr-atom)))
            {:encoded       encoded-total
             :sent          (:sent-frames final-tel)
             :dropped-gops  (:dropped-gops final-tel)
             :final-bitrate (:current-bitrate @dbr-atom)
             :descends      (:descend-count @dbr-atom)
             :ascends       (:ascend-count @dbr-atom)})
          (finally
            (when gaming-srv ((:stop! gaming-srv)))
            (pub-repl/detach!)
            (pub-repl/stop-nrepl! nrepl-srv)
            (sender/stop! async-tx)
            (cond
              nvenc?     (do (nvenc/destroy-nvenc-encoder! encoder)
                             (dxgi/destroy-gpu-pipeline! gpu-pipe))
              zero-copy? (do (hw-enc/destroy-hw-h264-encoder! encoder)
                             (dxgi/destroy-gpu-pipeline! gpu-pipe))
              :else      (do (enc/destroy-h264-encoder! encoder)
                             (screen/destroy-screen-capturer! capturer)))
            (mf/shutdown-mf! mf-ctx)
            ((:close! client))
            (when t-proxy ((:stop! t-proxy)))))))))

(defn run-publisher!
  [{:keys [source url loop? max-frames] :as cfg}]
  (let [running? (atom true)]
    (.addShutdownHook
     (Runtime/getRuntime)
     (Thread. ^Runnable #(reset! running? false)))
    (if (= "screen" source)
      (publish-screen! cfg running?)
      (flv-relay/relay-flv! source url {:loop? loop? :max-frames max-frames :running? running?}))))

(defn -main
  [& args]
  (run-publisher! (parse-args args)))
