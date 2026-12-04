(ns srs.rtmp.rtmp-quic-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.config :as config]
            [srs.core.hub :as hub]
            [srs.rtmp.client :as rtmp-client]
            [srs.rtmp.quic-client :as qclient]
            [srs.rtmp.quic-server :as qserver]))

(deftest parse-rtmpq-url-test
  (testing "rtmpq:// and quic:// URL parsing (default UDP 443 + Tencent-style auth query)"
    (let [u1 (qclient/parse-rtmpq-url "rtmpq://push.example.com/live/room1?txSecret=abc&txTime=123")
          u2 (qclient/parse-rtmpq-url "quic://127.0.0.1:4444/live/screen")]
      (is (= "push.example.com" (:host u1)))
      (is (= 443 (:port u1)))
      (is (= "live" (:app u1)))
      (is (= "room1?txSecret=abc&txTime=123" (:stream u1)))
      (is (= 4444 (:port u2)))
      (is (= "screen" (:stream u2))))))

(deftest rtmp-over-quic-end-to-end-publish-test
  (testing "Full RTMP 1.0 publish over real RFC 9000 QUIC TLS 1.3 (ALPN 'rtmp') + 0-RTT local QUIC stats"
    (let [cfg  (assoc config/default-config :hls-enabled? false)
          h    (hub/create-hub cfg)
          qsrv (qserver/start-server! h cfg 0)]
      (try
        (let [url    (str "rtmpq://127.0.0.1:" (:port qsrv) "/live/quic_pub")
              client (qclient/connect-publish! url)]
          (try
            (rtmp-client/send-metadata! client {"width" 1280.0 "height" 720.0 "framerate" 30.0})
            ;; AVC Sequence Header (0x17 0x00 ...)
            (rtmp-client/send-video! client 0 (byte-array [0x17 0x00 0x00 0x00 0x00 0x01 0x42 0x00 0x1E]))
            ;; AVC IDR Keyframe (0x17 0x01 ...)
            (rtmp-client/send-video! client 33 (byte-array [0x17 0x01 0x00 0x00 0x00 0x00 0x00 0x00 0x02 0x65 0x88]))
            ;; AVC Inter P-frame (0x27 0x01 ...)
            (rtmp-client/send-video! client 66 (byte-array [0x27 0x01 0x00 0x00 0x00 0x00 0x00 0x00 0x02 0x41 0x9A]))

            ;; Wait briefly for hub to ingest all 3 video tags
            (loop [i 0]
              (let [st (get @(:streams h) "/live/quic_pub")]
                (when (and (< i 50) (or (nil? st) (< (count (:frames @(:gop-cache st))) 2)))
                  (Thread/sleep 20)
                  (recur (inc i)))))

            (let [st   (get @(:streams h) "/live/quic_pub")
                  qst  ((:quic-stats client))]
              (is (some? st))
              (is (some? (:video-seq-hdr @(:gop-cache st))))
              (is (= 2 (count (:frames @(:gop-cache st)))))
              (is (pos? (:bytes-sent qst)))
              (is (pos? (:packets-sent qst)))
              (is (>= (:smoothed-rtt-ms qst) 0))
              (is (>= (:packets-lost qst) 0)))
            (finally
              ((:close! client)))))
        (finally
          ((:stop! qsrv)))))))
