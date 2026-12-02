(ns srs.player.app
  "Native Windows Vulkan / Direct3D 12 HTTP-FLV Player in pure Clojure (Java 21 FFM).
   Default mode (--decoder native) uses ZERO ffmpeg/ffprobe:
     - Pure Clojure HTTP(S)-FLV demuxer (srs.flv.demuxer)
     - Windows Media Foundation H.264 + AAC MFT decoders (srs.player.mf-decoder)
     - Direct3D 12 or Vulkan GPU renderer (srs.player.d3d12 / srs.player.vulkan)
     - javax.sound.sampled PCM audio output
   Optional fallback: --decoder ffmpeg (for HEVC or non-FLV inputs)."
  (:require [clojure.string :as str]
            [srs.core.gop-cache :as gop]
            [srs.flv.demuxer :as demux]
            [srs.hls.ts-muxer :as ts]
            [srs.player.d3d12 :as d3d12]
            [srs.player.mf-decoder :as mf]
            [srs.player.vulkan :as vk]
            [srs.player.win32 :as w])
  (:import [java.io BufferedInputStream BufferedReader DataInputStream EOFException InputStreamReader]
           [java.lang.foreign Arena]
           [java.util.concurrent ArrayBlockingQueue TimeUnit]
           [java.util.concurrent.atomic AtomicLong]
           [javax.sound.sampled AudioFormat AudioSystem DataLine$Info SourceDataLine])
  (:gen-class))

(set! *warn-on-reflection* true)

(defn parse-args
  [args]
  (loop [cfg {:url         "http://127.0.0.1:18080/live/hevc_480p.flv"
              :width       nil
              :height      nil
              :backend     "vulkan"
              :decoder     "native"
              :ffmpeg-bin  "ffmpeg"
              :ffprobe-bin "ffprobe"
              :hwaccel     nil
              :volume      "1.0"
              :mute?       false
              :max-frames  nil}
         xs  args]
    (if (empty? xs)
      (assoc cfg :hwaccel (or (:hwaccel cfg)
                              (if (= "vulkan" (:backend cfg)) "vulkan" "d3d12va")))
      (let [[flag & more] xs]
        (case flag
          "--url"         (recur (assoc cfg :url (first more)) (rest more))
          "--width"       (recur (assoc cfg :width (parse-long (first more))) (rest more))
          "--height"      (recur (assoc cfg :height (parse-long (first more))) (rest more))
          "--backend"     (recur (assoc cfg :backend (first more)) (rest more))
          "--decoder"     (recur (assoc cfg :decoder (first more)) (rest more))
          "--ffmpeg-bin"  (recur (assoc cfg :ffmpeg-bin (first more)) (rest more))
          "--ffprobe-bin" (recur (assoc cfg :ffprobe-bin (first more)) (rest more))
          "--hwaccel"     (recur (assoc cfg :hwaccel (first more)) (rest more))
          "--volume"      (recur (assoc cfg :volume (first more)) (rest more))
          "--mute"        (recur (assoc cfg :mute? true) more)
          "--max-frames"  (recur (assoc cfg :max-frames (parse-long (first more))) (rest more))
          (recur cfg more))))))

(defn- open-pcm-line!
  ^SourceDataLine [^long sample-rate ^long channels]
  (try
    (let [fmt  (AudioFormat. (float sample-rate) 16 (int channels) true false)
          info (DataLine$Info. SourceDataLine fmt)]
      (when (AudioSystem/isLineSupported info)
        (let [^SourceDataLine line (AudioSystem/getLine info)]
          (.open line fmt 32768)
          (.start line)
          line)))
    (catch Exception e
      (binding [*out* *err*]
        (println "[audio] failed to open audio line:" (.getMessage e)))
      nil)))

(defn- close-pcm-line!
  [^SourceDataLine line]
  (when line
    (try
      (.stop line)
      (.flush line)
      (.close line)
      (catch Exception _ nil))))

;; --- Native Zero-FFmpeg Pipeline (Pure Clojure FLV Demuxer + Windows Media Foundation) ---

(defn- read-initial-flv-info!
  "Read leading FLV tags until we have dimensions (from onMetaData) or AVC/AAC sequence headers.
   Returns {:dims [w h] :avc-seq pkt :aac-seq pkt :buffered [pkt ...]}."
  [^DataInputStream dis]
  (loop [n 0 dims nil avc-seq nil aac-seq nil buffered []]
    (if (or (>= n 16) (and dims avc-seq aac-seq))
      {:dims dims :avc-seq avc-seq :aac-seq aac-seq :buffered buffered}
      (if-let [tag (demux/read-tag dis)]
        (cond
          (= 18 (:message-type-id tag))
          (recur (inc n) (or dims (demux/parse-metadata-dimensions tag)) avc-seq aac-seq buffered)

          (gop/video-seq-header? tag)
          (recur (inc n) dims tag aac-seq buffered)

          (gop/audio-seq-header? tag)
          (recur (inc n) dims avc-seq tag buffered)

          :else
          (let [next-buf (conj buffered tag)]
            (if (and avc-seq (>= (count next-buf) 2))
              {:dims dims :avc-seq avc-seq :aac-seq aac-seq :buffered next-buf}
              (recur (inc n) dims avc-seq aac-seq next-buf))))
        {:dims dims :avc-seq avc-seq :aac-seq aac-seq :buffered buffered}))))

(defn- start-native-mf-pipeline!
  "Run pure Clojure HTTP-FLV demuxing + Windows Media Foundation H.264/AAC decoding on a Virtual Thread.
   Zero ffmpeg.exe or ffprobe.exe dependencies!"
  [{:keys [mute?]} flv-conn init-info width height pix-fmt ^ArrayBlockingQueue frame-queue running?]
  (let [audio-bytes (AtomicLong. 0)
        bgra?       (= "bgra" pix-fmt)
        t
        (Thread/startVirtualThread
         (fn []
           (with-open [mf-arena (Arena/ofConfined)]
             (let [mf-ctx     (mf/init-mf! mf-arena)
                   h264-dec   (mf/create-h264-decoder! mf-ctx width height)
                   avc-cfg    (atom (when-let [s (:avc-seq init-info)] (ts/parse-avc-config (:payload s))))
                   aac-dec    (atom nil)
                   pcm-line   (atom nil)
                   base-ts    (volatile! nil)
                   base-ns    (volatile! nil)
                   init-aac!  (fn [aac-tag]
                                (when (and (not mute?) aac-tag (nil? @aac-dec))
                                  (try
                                    (let [ad (mf/create-aac-decoder! mf-ctx (:payload aac-tag))]
                                      (reset! aac-dec ad)
                                      (reset! pcm-line (open-pcm-line! (:sample-rate ad) (:channels ad))))
                                    (catch Exception e
                                      (binding [*out* *err*]
                                        (println "[mf-aac] init error:" (.getMessage e)))))))
                   pace-ts!   (fn [^long ts-ms]
                                (when (nil? @base-ts)
                                  (vreset! base-ts ts-ms)
                                  (vreset! base-ns (System/nanoTime)))
                                (let [rel-ms    (- ts-ms ^long @base-ts)
                                      elapsed-ms (quot (- (System/nanoTime) ^long @base-ns) 1000000)
                                      wait-ms   (- rel-ms elapsed-ms)]
                                  (when (and (> wait-ms 2) (< wait-ms 5000))
                                    (Thread/sleep wait-ms))))
                   process-tag!
                   (fn [{:keys [message-type-id timestamp ^bytes payload] :as tag}]
                     (cond
                       (gop/video-seq-header? tag)
                       (when-let [c (ts/parse-avc-config payload)]
                         (reset! avc-cfg c))

                       (gop/audio-seq-header? tag)
                       (init-aac! tag)

                       (= 9 message-type-id)
                       (when-let [cfg @avc-cfg]
                         (let [kf?     (gop/video-keyframe? tag)
                               annex-b (ts/avc-rtmp->annex-b payload cfg kf?)]
                           (when annex-b
                             (pace-ts! (long (or timestamp 0)))
                             (doseq [px (mf/decode-h264-frame! h264-dec annex-b (long (or timestamp 0)) width height bgra?)]
                               (when-not (.offer frame-queue px)
                                 (.poll frame-queue)
                                 (.offer frame-queue px))))))

                       (= 8 message-type-id)
                       (when-let [ad @aac-dec]
                         (when-let [^SourceDataLine line @pcm-line]
                           (doseq [^bytes pcm (mf/decode-aac-frame! ad payload (long (or timestamp 0)))]
                             (let [aligned (bit-and (alength pcm) (bit-not 3))]
                               (when (pos? aligned)
                                 (.write line pcm 0 aligned)
                                 (.addAndGet audio-bytes aligned))))))

                       :else nil))]
               (try
                 (when-let [a (:aac-seq init-info)]
                   (init-aac! a))
                 (doseq [tag (:buffered init-info)]
                   (when @running?
                     (process-tag! tag)))
                 (let [^DataInputStream dis (:dis flv-conn)]
                   (while @running?
                     (if-let [tag (demux/read-tag dis)]
                       (process-tag! tag)
                       (reset! running? false))))
                 (catch Exception e
                   (when @running?
                     (binding [*out* *err*]
                       (println "[mf-pipeline] error:" (.getMessage e)))))
                 (finally
                   (close-pcm-line! @pcm-line)
                   (when-let [ad @aac-dec] (mf/destroy-decoder! ad))
                   (mf/destroy-decoder! h264-dec)
                   (mf/shutdown-mf! mf-ctx)
                   ((:close! flv-conn))))))))]
    {:bytes  audio-bytes
     :thread t
     :stop!  (fn [] ((:close! flv-conn)))}))

;; --- Optional FFmpeg Fallback Pipeline (--decoder ffmpeg) ---

(defn- probe-stream-dimensions-ffmpeg
  [{:keys [ffprobe-bin url]}]
  (try
    (let [cmd  [(or ffprobe-bin "ffprobe")
                "-hide_banner" "-v" "error"
                "-select_streams" "v:0"
                "-show_entries" "stream=width,height"
                "-of" "csv=p=0:s=x"
                url]
          proc (.start (ProcessBuilder. ^java.util.List cmd))]
      (with-open [rdr (BufferedReader. (InputStreamReader. (.getInputStream proc)))]
        (let [line (some-> (.readLine rdr) str/trim)
              _    (.waitFor proc 5 TimeUnit/SECONDS)]
          (when line
            (let [[w-s h-s] (str/split line #"x")
                  w (parse-long w-s)
                  h (parse-long h-s)]
              (when (and (some? w) (some? h) (pos? w) (pos? h))
                [w h]))))))
    (catch Exception _ nil)))

(defn- start-ffmpeg-pipeline!
  [{:keys [ffmpeg-bin hwaccel url volume mute?]} width height pix-fmt ^ArrayBlockingQueue frame-queue running?]
  (let [frame-bytes (* (int width) (int height) 4)
        hw-args     (when (and hwaccel (not= "none" hwaccel)) ["-hwaccel" hwaccel])
        v-cmd       (vec (concat
                          [ffmpeg-bin "-hide_banner" "-loglevel" "error"
                           "-readrate" "1.0" "-readrate_initial_burst" "0.05"
                           "-flags" "low_delay"]
                          hw-args
                          ["-i" url "-an"
                           "-vf" (str "scale=" width ":" height ":flags=fast_bilinear")
                           "-f" "rawvideo" "-pix_fmt" (or pix-fmt "rgba") "pipe:1"]))
        v-proc      (.start (ProcessBuilder. ^java.util.List v-cmd))
        _           (Thread/startVirtualThread
                     (fn []
                       (try
                         (let [dis (DataInputStream. (BufferedInputStream. (.getInputStream v-proc) (* frame-bytes 2)))]
                           (while @running?
                             (let [buf (byte-array frame-bytes)]
                               (.readFully dis buf)
                               (when-not (.offer frame-queue buf)
                                 (.poll frame-queue)
                                 (.offer frame-queue buf)))))
                         (catch EOFException _ nil)
                         (catch Exception _ nil))))
        audio-bytes (AtomicLong. 0)
        a-stop      (if mute?
                      (fn [])
                      (if-let [^SourceDataLine line (open-pcm-line! 44100 2)]
                        (let [a-cmd [ffmpeg-bin "-hide_banner" "-loglevel" "error"
                                     "-readrate" "1.0" "-readrate_initial_burst" "0.05"
                                     "-flags" "low_delay" "-i" url "-vn"
                                     "-af" (str "volume=" (or volume "1.0"))
                                     "-f" "s16le" "-ar" "44100" "-ac" "2" "pipe:1"]
                              a-proc (.start (ProcessBuilder. ^java.util.List a-cmd))]
                          (Thread/startVirtualThread
                           (fn []
                             (try
                               (let [is (.getInputStream a-proc)
                                     buf (byte-array 4096)]
                                 (loop [carry 0]
                                   (when @running?
                                     (let [n (.read is buf carry (- 4096 carry))]
                                       (when (pos? n)
                                         (let [total (+ carry n)
                                               aligned (bit-and total (bit-not 3))
                                               rem-b (- total aligned)]
                                           (when (pos? aligned)
                                             (.write line buf 0 aligned)
                                             (.addAndGet audio-bytes aligned))
                                           (when (pos? rem-b)
                                             (System/arraycopy buf aligned buf 0 rem-b))
                                           (recur rem-b)))))))
                               (catch Exception _ nil))))
                          (fn []
                            (.destroy a-proc)
                            (when-not (.waitFor a-proc 2 TimeUnit/SECONDS) (.destroyForcibly a-proc))
                            (close-pcm-line! line)))
                        (fn [])))]
    {:bytes audio-bytes
     :stop! (fn []
              (a-stop)
              (.destroy v-proc)
              (when-not (.waitFor v-proc 2 TimeUnit/SECONDS) (.destroyForcibly v-proc)))}))

;; --- Main Player Loop ---

(defn run-player!
  [{:keys [url width height max-frames mute? hwaccel backend decoder] :as cfg}]
  (let [native?     (= "native" decoder)
        vk?         (= "vulkan" backend)
        backend-lbl (if vk? "Vulkan" "D3D12")
        dec-lbl     (if native? "MediaFoundation (Zero-FFmpeg)" (str "ffmpeg/" (or hwaccel "cpu")))
        flv-conn    (when native? (demux/open-http-flv! url))
        init-info   (when native? (read-initial-flv-info! (:dis flv-conn)))
        [probed-w probed-h]
        (when (or (nil? width) (nil? height))
          (if native?
            (or (:dims init-info)
                (when-let [kf (some #(when (gop/video-keyframe? %) %) (:buffered init-info))]
                  (mf/probe-h264-dimensions! (:payload (:avc-seq init-info)) (:payload kf)))
                [960 540])
            (or (probe-stream-dimensions-ffmpeg cfg) [960 540])))
        w-long      (long (or width probed-w))
        h-long      (long (or height probed-h))
        running?    (atom true)
        frame-queue (ArrayBlockingQueue. 6)]
    (with-open [arena (Arena/ofConfined)]
      (let [win-apis (w/create-win32-apis arena)
            win      (w/create-window! arena win-apis
                                       (str "srs-clj " backend-lbl " Player [" dec-lbl "] — " url)
                                       w-long h-long)
            renderer (if vk?
                       (vk/create-renderer! arena win-apis (:hinstance win) (:hwnd win) w-long h-long)
                       (d3d12/create-renderer! arena win-apis (:hwnd win) w-long h-long))
            actual-w (long (:width renderer))
            actual-h (long (:height renderer))
            pix-fmt  (or (:pix-fmt renderer) "rgba")
            pipeline (if native?
                       (start-native-mf-pipeline! cfg flv-conn init-info actual-w actual-h pix-fmt frame-queue running?)
                       (start-ffmpeg-pipeline! cfg actual-w actual-h pix-fmt frame-queue running?))]
        (println (str backend-lbl " Player initialized (" actual-w "x" actual-h
                      ", Format=" pix-fmt
                      ", RowPitch=" (:row-pitch renderer)
                      ", Decode=" dec-lbl
                      ", Audio=" (if mute? "MUTED" "PCM") ")"))
        (println (str "  Source: " url))
        (try
          (let [start-ns (System/nanoTime)
                rendered
                (loop [n 0]
                  (if (and @running?
                           (w/pump-messages! win)
                           (or (nil? max-frames) (< n (long max-frames))))
                    (if-let [^bytes frame (.poll frame-queue 5 TimeUnit/MILLISECONDS)]
                      (do
                        (if vk?
                          (vk/render-frame! renderer frame)
                          (d3d12/render-rgba-frame! renderer frame))
                        (recur (inc n)))
                      (recur n))
                    n))
                elapsed-s   (/ (- (System/nanoTime) start-ns) 1e9)
                audio-total (.get ^AtomicLong (:bytes pipeline))]
            (println (format "%s Player exited cleanly. Rendered %d frames in %.2fs (%.1f fps), audio played: %d bytes"
                             backend-lbl rendered elapsed-s (if (pos? elapsed-s) (/ rendered elapsed-s) 0.0) audio-total)))
          (finally
            (reset! running? false)
            ((:stop! pipeline))
            (if vk?
              (vk/destroy-renderer! renderer)
              (d3d12/destroy-renderer! renderer))))))))

(defn -main
  [& args]
  (run-player! (parse-args args)))
