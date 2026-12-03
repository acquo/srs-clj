(ns srs.moq.moq-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.config :as config]
            [srs.core.hub :as hub]
            [srs.moq.client :as moq-client]
            [srs.moq.server :as moq-server]
            [srs.moq.wire :as moq]
            [srs.rtmp.protocol :as proto])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream]
           [java.util Arrays]))

(deftest quic-varint-roundtrip-test
  (testing "RFC 9000 QUIC VarInt 1/2/4/8-byte encoding & decoding"
    (doseq [v [0 1 63 64 16383 16384 1073741823 1073741824 4294967296 0xFF000007]]
      (let [bos (ByteArrayOutputStream.)]
        (moq/write-varint! bos v)
        (let [decoded (moq/read-varint! (ByteArrayInputStream. (.toByteArray bos)))]
          (is (= v decoded)))))))

(deftest moq-control-and-subgroup-codec-test
  (testing "MoQ Control Messages and Subgroup-per-GOP Objects round-trip cleanly"
    (let [bos (ByteArrayOutputStream.)]
      (moq/write-client-setup! bos moq/role-publisher)
      (moq/write-server-setup! bos moq/role-pubsub)
      (moq/write-announce! bos ["live" "demo"])
      (moq/write-announce-ok! bos ["live" "demo"])
      (moq/write-subscribe! bos {:sub-id 1 :track-alias 7 :ns-tuple ["live" "demo"] :track-name "demo"})
      (moq/write-subscribe-ok! bos 1)
      (let [in (ByteArrayInputStream. (.toByteArray bos))]
        (is (= {:type :client-setup :versions [moq/moq-version-07]} (moq/read-ctrl-msg! in)))
        (is (= {:type :server-setup :version moq/moq-version-07} (moq/read-ctrl-msg! in)))
        (is (= {:type :announce :ns-tuple ["live" "demo"]} (moq/read-ctrl-msg! in)))
        (is (= {:type :announce-ok :ns-tuple ["live" "demo"]} (moq/read-ctrl-msg! in)))
        (is (= :subscribe (:type (moq/read-ctrl-msg! in))))
        (is (= {:type :subscribe-ok :sub-id 1} (moq/read-ctrl-msg! in)))))
    (let [bos (ByteArrayOutputStream.)
          pay (byte-array [0x17 0x01 0 0 0 1 2 3])]
      (moq/write-subgroup-header! bos {:track-alias 1 :group-id 42 :subgroup-id 0 :priority 128})
      (moq/write-object! bos {:object-id 0 :timestamp-ms 1234 :kind moq/obj-kind-video-kf :payload pay})
      (let [in  (ByteArrayInputStream. (.toByteArray bos))
            hdr (moq/read-subgroup-header! in)
            obj (moq/read-object! in)]
        (is (= 42 (:group-id hdr)))
        (is (= 0 (:object-id obj)))
        (is (= 1234 (:timestamp-ms obj)))
        (is (= moq/obj-kind-video-kf (:kind obj)))
        (is (Arrays/equals pay ^bytes (:payload obj)))))))

(deftest real-quic-moq-publish-and-subscribe-e2e-test
  (testing "Real QUIC TLS 1.3 (ALPN moq-00): MoQ Publisher -> MoQ Relay Server -> Hub -> MoQ Subscriber across 2 GOPs"
    (let [h   (hub/create-hub (assoc config/default-config :hls-enabled? false))
          srv (moq-server/start-moq-server! h {:moq-port 0})]
      (try
        (let [url      (str "moq://127.0.0.1:" (:port srv) "/live/moq_e2e")
              pub      (moq-client/connect-publish! url)
              received (atom [])
              sub      (moq-client/connect-subscribe! url #(swap! received conj %))]
          (try
            (let [avcc (byte-array [0x17 0x00 0 0 0 0x01 0x42 0x00 0x1F 0xFF 0xE1 0 4 0x67 0x42 0 0x1F 1 0 4 0x68 0xCE 0x3C 0x80])
                  kf   (byte-array [0x17 0x01 0 0 0 0 0 0 4 0x65 1 2 3])
                  pf   (byte-array [0x27 0x01 0 0 0 0 0 0 4 0x41 4 5 6])]
              (moq-client/send-tag! pub {:message-type-id proto/msg-video :timestamp 0 :payload avcc})
              ;; GOP 1 (opens QUIC uni-stream Group 1)
              (moq-client/send-tag! pub {:message-type-id proto/msg-video :timestamp 0 :payload kf})
              (moq-client/send-tag! pub {:message-type-id proto/msg-video :timestamp 33 :payload pf})
              (moq-client/send-tag! pub {:message-type-id proto/msg-video :timestamp 66 :payload pf})
              (Thread/sleep 100)
              ;; GOP 2 (opens fresh QUIC uni-stream Group 2!)
              (moq-client/send-tag! pub {:message-type-id proto/msg-video :timestamp 1000 :payload kf})
              (moq-client/send-tag! pub {:message-type-id proto/msg-video :timestamp 1033 :payload pf})
              ;; Wait up to 2s for all QUIC objects to arrive at Subscriber
              (loop [i 0]
                (when (and (< i 40) (< (count @received) 6))
                  (Thread/sleep 50)
                  (recur (inc i))))
              (let [objs   @received
                    groups (set (map :group-id objs))
                    kfs    (filter #(= moq/obj-kind-video-kf (:kind %)) objs)]
                (is (>= (count objs) 6))
                (is (>= (count groups) 2)) ;; Proves 2 separate QUIC unidirectional Subgroup streams!
                (is (= 2 (count kfs)))))
            (finally
              ((:close! sub))
              ((:close! pub)))))
        (finally
          ((:stop! srv)))))))
