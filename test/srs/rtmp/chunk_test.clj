(ns srs.rtmp.chunk-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.rtmp.chunk :as chunk])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream DataInputStream DataOutputStream]
           [java.util Arrays]))

(deftest chunk-split-and-reassemble-test
  (testing "Large payload split across multiple 128-byte chunks and reassembled cleanly"
    (let [payload (byte-array (map #(unchecked-byte (mod % 251)) (range 1000)))
          msg     {:csid 6
                   :timestamp 12345
                   :message-type-id 9
                   :message-stream-id 1
                   :payload payload}
          baos    (ByteArrayOutputStream.)
          dos     (DataOutputStream. baos)
          wstate  (chunk/create-writer-state)
          rstate  (chunk/create-reader-state)]
      (chunk/write-message! dos wstate msg)
      (let [dis     (DataInputStream. (ByteArrayInputStream. (.toByteArray baos)))
            decoded (chunk/read-message dis rstate)]
        (is (= 6 (:csid decoded)))
        (is (= 12345 (:timestamp decoded)))
        (is (= 9 (:message-type-id decoded)))
        (is (= 1 (:message-stream-id decoded)))
        (is (Arrays/equals payload ^bytes (:payload decoded)))))))

(deftest chunk-extended-timestamp-and-large-csid-test
  (testing "Extended timestamp (>= 0xFFFFFF) and 2-byte/3-byte csid"
    (let [payload (byte-array (repeat 300 (byte 0x5A)))
          msg     {:csid 350
                   :timestamp 0x1000010
                   :message-type-id 8
                   :message-stream-id 7
                   :payload payload}
          baos    (ByteArrayOutputStream.)
          dos     (DataOutputStream. baos)
          wstate  (chunk/create-writer-state)
          rstate  (chunk/create-reader-state)]
      (chunk/write-message! dos wstate msg)
      (let [dis     (DataInputStream. (ByteArrayInputStream. (.toByteArray baos)))
            decoded (chunk/read-message dis rstate)]
        (is (= 350 (:csid decoded)))
        (is (= 0x1000010 (:timestamp decoded)))
        (is (= 8 (:message-type-id decoded)))
        (is (= 7 (:message-stream-id decoded)))
        (is (Arrays/equals payload ^bytes (:payload decoded)))))))
