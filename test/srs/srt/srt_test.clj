(ns srs.srt.srt-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.config :as config]
            [srs.core.hub :as hub]
            [srs.hls.ts-muxer :as ts-mux]
            [srs.rtmp.protocol :as proto]
            [srs.srt.client :as srt-client]
            [srs.srt.protocol :as srt]
            [srs.srt.server :as srt-server]
            [srs.srt.ts-demuxer :as ts-demux])
  (:import [java.io ByteArrayOutputStream]))

(deftest srt-stream-id-codec-test
  (testing "32-bit word byte-reversed StreamID encode/decode round-trip and SRS parser"
    (let [sid     "#!::r=live/livestream,m=publish"
          encoded (srt/sid-encode-bytes sid)
          decoded (srt/sid-decode-bytes encoded)
          parsed  (srt/parse-stream-id decoded)]
      (is (zero? (mod (alength encoded) 4)))
      (is (= sid decoded))
      (is (= "live" (:app parsed)))
      (is (= "livestream" (:name parsed)))
      (is (= "/live/livestream" (:stream-key parsed)))
      (is (= :publish (:mode parsed))))
    (let [p2 (srt/parse-stream-id "#!::r=live/show,m=request")]
      (is (= :play (:mode p2)))
      (is (= "/live/show" (:stream-key p2))))))

(deftest srt-packet-codec-roundtrip-test
  (testing "SRT Data, Handshake (HSREQ + StreamID), ACK, ACKACK, NAK round-trip"
    (let [dp  (srt/encode-data-packet {:seq 12345 :msg-no 7 :rexmit? false
                                       :timestamp 99000 :dest-sockid 0x10001
                                       :payload (.getBytes "hello-srt")})
          dec (srt/decode-packet dp (alength dp))]
      (is (= :data (:kind dec)))
      (is (= 12345 (:seq dec)))
      (is (= 7 (:msg-no dec)))
      (is (= 0x10001 (:dest-sockid dec)))
      (is (= "hello-srt" (String. ^bytes (:payload dec)))))
    (let [hs  (srt/encode-handshake {:version 5 :ext-field 5 :init-seq 100 :hs-type srt/hs-type-conclusion
                                     :src-sockid 0x2222 :syn-cookie 0x3333 :dest-sockid 0x1111
                                     :hs-ext-type srt/hs-ext-hsreq :latency 120
                                     :stream-id "#!::r=live/demo,m=publish"})
          dh  (srt/decode-packet hs (alength hs))]
      (is (= :control (:kind dh)))
      (is (= srt/ctrl-handshake (:ctrl-type dh)))
      (is (= "#!::r=live/demo,m=publish" (get-in dh [:extensions :stream-id])))
      (is (= 120 (get-in dh [:extensions :hsreq :rcv-latency]))))
    (let [nk (srt/encode-nak {:losses [10 11 15] :timestamp 500 :dest-sockid 0x99})
          dn (srt/decode-packet nk (alength nk))]
      (is (= [10 11 15] (:losses dn))))))

(deftest srt-end-to-end-publish-to-hub-test
  (testing "Pure Clojure SRT client handshakes & publishes MPEG-TS H.264 to SRT server -> hub GOP cache"
    (let [h   (hub/create-hub (assoc config/default-config :hls-enabled? false))
          srv (srt-server/start-srt-server! h {:srt-port 0})]
      (try
        (let [url (str "srt://127.0.0.1:" (:port srv) "?streamid=#!::r=live/srt_unit,m=publish&latency=120")
              cli (srt-client/connect-publish! url)]
          (try
            ;; Fake AVC seq header (SPS=0x67 42 00 1F, PPS=0x68 CE 3C 80) + IDR frame
            (let [avcc (byte-array [0x17 0x00 0 0 0
                                    0x01 0x42 0x00 0x1F 0xFF
                                    0xE1 0x00 0x04 0x67 0x42 0x00 0x1F
                                    0x01 0x00 0x04 0x68 0xCE 0x3C 0x80])
                  idr  (let [b (byte-array (+ 5 4 400))]
                         (aset-byte b 0 (byte 0x17))
                         (aset-byte b 1 (byte 0x01))
                         (aset-byte b 7 (byte 0x01))
                         (aset-byte b 8 (unchecked-byte 0x90))
                         (aset-byte b 9 (byte 0x65)) ;; IDR slice NALU
                         b)]
              (srt-client/send-tag! cli {:message-type-id proto/msg-video :timestamp 0 :payload avcc})
              (dotimes [i 8]
                (srt-client/send-tag! cli {:message-type-id proto/msg-video :timestamp (* i 40) :payload idr}))
              (Thread/sleep 200)
              (let [streams (hub/snapshot-streams h)
                    s       (first (filter #(= "/live/srt_unit" (:id %)) streams))]
                (is (some? s))
                (is (true? (get-in s [:publish :active])))
                (is (pos? (:frames_in s)))))
            (finally
              ((:close! cli)))))
        (finally
          ((:stop! srv)))))))
