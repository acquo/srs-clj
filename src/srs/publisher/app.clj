(ns srs.publisher.app
  "Production Pure Clojure Zero-FFmpeg RTMP Publisher CLI.
   Supports:
     1. Screen capture -> Media Foundation H.264 -> Async Whole-GOP Sender + DBR (LogDescend/LadderAscend + Force-IDR) -> RTMP:
        clojure -M:publish --source screen --url rtmp://127.0.0.1:19350/live/screen --width 1280 --height 720 --fps 30
     2. Local .flv file or live HTTP(S)-FLV -> RTMP relay (zero re-encoding):
        clojure -M:publish --source sample.flv --loop --url rtmp://127.0.0.1:19350/live/vod"
  (:require [srs.player.mf-decoder :as mf]
            [srs.publisher.dbr :as dbr]
            [srs.publisher.flv-relay :as flv-relay]
            [srs.publisher.mf-encoder :as enc]
            [srs.publisher.screen :as screen]
            [srs.publisher.sender :as sender]
            [srs.rtmp.client :as rtmp]
            [srs.rtmp.protocol :as proto])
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
              :dbr?        true
              :loop?       false
              :max-frames  nil}
         xs  args]
    (if (empty? xs)
      cfg
      (let [[flag & more] xs]
        (case flag
          "--source"      (recur (assoc cfg :source (first more)) (rest more))
          "--url"         (recur (assoc cfg :url (first more)) (rest more))
          "--width"       (recur (assoc cfg :width (parse-long (first more))) (rest more))
          "--height"      (recur (assoc cfg :height (parse-long (first more))) (rest more))
          "--fps"         (recur (assoc cfg :fps (parse-long (first more))) (rest more))
          "--bitrate"     (recur (assoc cfg :bitrate (parse-long (first more))) (rest more))
          "--min-bitrate" (recur (assoc cfg :min-bitrate (parse-long (first more))) (rest more))
          "--no-dbr"      (recur (assoc cfg :dbr? false) more)
          "--loop"        (recur (assoc cfg :loop? true) more)
          "--max-frames"  (recur (assoc cfg :max-frames (parse-long (first more))) (rest more))
          (recur cfg more))))))

(defn publish-screen!
  "Capture Windows desktop via GDI, encode to H.264 via Media Foundation MFT, and publish over RTMP
   using a decoupled Async Whole-GOP Sender + DBR (Logarithmic Descend / Ladder Ascend) + Force-IDR."
  [{:keys [url width height fps bitrate min-bitrate dbr? max-frames]} running?]
  (let [w-l      (long width)
        h-l      (long height)
        fps-l    (long fps)
        br-l     (long bitrate)
        min-br-l (long min-bitrate)
        frame-ms (quot 1000 (max 1 fps-l))
        client   (rtmp/connect-publish! url)]
    (with-open [arena (Arena/ofConfined)]
      (let [mf-ctx   (mf/init-mf! arena)
            capturer (screen/create-screen-capturer! arena w-l h-l)
            encoder  (enc/create-h264-encoder! mf-ctx w-l h-l fps-l br-l)
            dbr-atom (atom (dbr/create-controller {:min-bitrate         min-br-l
                                                   :max-bitrate         br-l
                                                   :descend-cooldown-ms 2000
                                                   :ascend-interval-ms  4000}))
            async-tx (sender/start-async-sender!
                      client
                      {:max-frames          (max 30 (* 2 fps-l))
                       :max-bytes           (* 1024 1024)
                       :congestion-queue-ms 300
                       :congestion-send-ms  100
                       :on-need-keyframe!   (fn []
                                              (enc/force-keyframe! encoder)
                                              (println "[Whole-GOP] Dropped stale GOP -> forced fresh IDR keyframe (0 artifacts)"))})
            sent-seq (volatile! false)
            last-log (volatile! (System/currentTimeMillis))
            start-ns (System/nanoTime)]
        (println (str "RTMP Screen Publisher started -> " url))
        (println (str "  Desktop: " (:src-w capturer) "x" (:src-h capturer)
                      " -> Output: " w-l "x" h-l "@" fps-l "fps"
                      " (" (quot min-br-l 1000) "~" (quot br-l 1000) " kbps"
                      (when dbr? ", DBR=LogDescend+LadderAscend+WholeGOP+ForceIDR")
                      ", MediaFoundation H.264, Zero-FFmpeg)"))
        (rtmp/send-metadata! client
                             {"width"         (double w-l)
                              "height"        (double h-l)
                              "framerate"     (double fps-l)
                              "videodatarate" (double (quot br-l 1000))
                              "videocodecid"  7.0
                              "encoder"       "srs-clj MediaFoundation H.264"})
        (try
          (let [encoded-total
                (loop [idx 0 encoded 0]
                  (if (or (not @running?)
                          (some? (:error (sender/telemetry async-tx)))
                          (and max-frames (>= encoded (long max-frames))))
                    encoded
                    (let [target-ms (* idx frame-ms)
                          nv12      (screen/capture-nv12! capturer)
                          aus       (enc/encode-nv12-frame! encoder nv12 target-ms)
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
                      (when (and dbr? (pos? (count aus)))
                        (let [{:keys [state action bitrate prev-bitrate]}
                              (dbr/step @dbr-atom now-ms {:congested? (:congested? tel)
                                                          :send-ms    (:last-send-ms tel)})]
                          (reset! dbr-atom state)
                          (when (not= action :hold)
                            (let [ok? (enc/set-bitrate! encoder bitrate)]
                              (when (= action :descend)
                                (enc/force-keyframe! encoder))
                              (println (format "[DBR] %s: %d kbps -> %d kbps (q=%d/%dms, tx=%d kbps, dropGOP=%d, applied=%s)"
                                               (if (= action :descend) "Logarithmic descend" "Ladder ascend")
                                               (quot prev-bitrate 1000) (quot bitrate 1000)
                                               (:queue-frames tel) (:queue-age-ms tel)
                                               (:tx-kbps tel) (:dropped-gops tel) ok?))))))
                      (when (>= (- now-ms ^long @last-log) 2000)
                        (vreset! last-log now-ms)
                        (println (format "[STAT] target=%d kbps | tx=%d kbps | q=%df (%dms) | sent=%d | dropGOP=%d"
                                         (quot (long (:current-bitrate @dbr-atom)) 1000)
                                         (:tx-kbps tel) (:queue-frames tel) (:queue-age-ms tel)
                                         (:sent-frames tel) (:dropped-gops tel))))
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
            (sender/stop! async-tx)
            (enc/destroy-h264-encoder! encoder)
            (screen/destroy-screen-capturer! capturer)
            (mf/shutdown-mf! mf-ctx)
            ((:close! client))))))))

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
