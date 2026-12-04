(ns srs.config
  "Server configuration and CLI argument parsing.")

(def default-config
  {:rtmp-host         "0.0.0.0"
   :rtmp-port         1935
   :http-api-host     "0.0.0.0"
   :http-api-port     1985
   :http-flv-host     "0.0.0.0"
   :http-flv-port     8080
   :srt-port          10080
   :rtc-port          8000
   :rtc-candidate-ip  "127.0.0.1"
   :moq-port          4443
   :rtmp-quic-port    4444
   :hls-enabled?       true
   :hls-fragment-ms    2000
   :hls-window-size    5
   :ffmpeg-bin         "ffmpeg"
   :transcode-profiles []
   :hooks              {:on-publish   nil
                       :on-unpublish nil
                       :on-play      nil
                       :on-stop      nil
                       :timeout-ms   3000}
   :nrepl-enabled?    true
   :nrepl-host        "127.0.0.1"
   :nrepl-port        7888
   :chunk-size        4096
   :window-ack-size   2500000
   :peer-bandwidth    2500000
   :gop-cache?        true
   :max-gop-frames    300
   :player-queue-size  512
   :version            "0.6.0-clj"})

(defn parse-args
  "Parse CLI flags for ports, HLS, WebHooks, and nREPL."
  [args]
  (loop [cfg default-config
         xs  args]
    (if (empty? xs)
      cfg
      (let [[flag & more] xs]
        (case flag
          "--rtmp-port"         (recur (assoc cfg :rtmp-port (parse-long (first more))) (rest more))
          "--rtmp-host"         (recur (assoc cfg :rtmp-host (first more)) (rest more))
          "--http-port"         (recur (assoc cfg :http-api-port (parse-long (first more))) (rest more))
          "--http-host"         (recur (assoc cfg :http-api-host (first more)) (rest more))
          "--http-flv-port"     (recur (assoc cfg :http-flv-port (parse-long (first more))) (rest more))
          "--http-flv-host"     (recur (assoc cfg :http-flv-host (first more)) (rest more))
          "--srt-port"          (recur (assoc cfg :srt-port (parse-long (first more))) (rest more))
          "--no-srt"            (recur (assoc cfg :srt-port 0) more)
          "--rtc-port"          (recur (assoc cfg :rtc-port (parse-long (first more))) (rest more))
          "--rtc-ip"            (recur (assoc cfg :rtc-candidate-ip (first more)) (rest more))
          "--no-rtc"            (recur (assoc cfg :rtc-port -1) more)
          "--moq-port"          (recur (assoc cfg :moq-port (parse-long (first more))) (rest more))
          "--no-moq"            (recur (assoc cfg :moq-port -1) more)
          "--rtmp-quic-port"    (recur (assoc cfg :rtmp-quic-port (parse-long (first more))) (rest more))
          "--no-rtmp-quic"      (recur (assoc cfg :rtmp-quic-port -1) more)
          "--no-hls"            (recur (assoc cfg :hls-enabled? false) more)
          "--hls-fragment-ms"   (recur (assoc cfg :hls-fragment-ms (parse-long (first more))) (rest more))
          "--hls-window"        (recur (assoc cfg :hls-window-size (parse-long (first more))) (rest more))
          "--transcode"         (recur (update cfg :transcode-profiles conj (first more)) (rest more))
          "--ffmpeg-bin"        (recur (assoc cfg :ffmpeg-bin (first more)) (rest more))
          "--hook-on-publish"   (recur (assoc-in cfg [:hooks :on-publish] (first more)) (rest more))
          "--hook-on-unpublish" (recur (assoc-in cfg [:hooks :on-unpublish] (first more)) (rest more))
          "--hook-on-play"      (recur (assoc-in cfg [:hooks :on-play] (first more)) (rest more))
          "--hook-on-stop"      (recur (assoc-in cfg [:hooks :on-stop] (first more)) (rest more))
          "--nrepl-port"        (recur (assoc cfg :nrepl-port (parse-long (first more))) (rest more))
          "--nrepl-host"        (recur (assoc cfg :nrepl-host (first more)) (rest more))
          "--no-nrepl"          (recur (assoc cfg :nrepl-enabled? false) more)
          "--chunk-size"        (recur (assoc cfg :chunk-size (parse-long (first more))) (rest more))
          "--no-gop-cache"      (recur (assoc cfg :gop-cache? false) more)
          (recur cfg more))))))
