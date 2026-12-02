(ns srs.flv.muxer-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.flv.muxer :as muxer]
            [srs.http.flv :as http-flv]))

(deftest flv-header-and-tag-encoding-test
  (testing "13-byte FLV header"
    (let [hdr (muxer/flv-header-bytes true true)]
      (is (= 13 (alength hdr)))
      (is (= [(byte \F) (byte \L) (byte \V) (byte 1) (byte 5)
              (byte 0) (byte 0) (byte 0) (byte 9)
              (byte 0) (byte 0) (byte 0) (byte 0)]
             (vec hdr)))))

  (testing "FLV tag encoding with extended timestamp and PreviousTagSize"
    (let [payload (byte-array [(byte 0x17) (byte 0x01) (unchecked-byte 0xAA)])
          ;; ts = 0x02010203 -> lower 24 = 0x01 0x02 0x03, ext = 0x02
          tag     (muxer/encode-tag 9 0x02010203 payload)]
      (is (= (+ 11 3 4) (alength tag)))
      ;; TagType = 9 (video)
      (is (= 9 (bit-and (aget tag 0) 0xFF)))
      ;; DataSize = 3
      (is (= [0 0 3] (mapv #(bit-and (aget tag %) 0xFF) [1 2 3])))
      ;; Timestamp + TimestampExtended
      (is (= [0x01 0x02 0x03 0x02] (mapv #(bit-and (aget tag %) 0xFF) [4 5 6 7])))
      ;; Payload
      (is (= [0x17 0x01 0xAA] (mapv #(bit-and (aget tag %) 0xFF) [11 12 13])))
      ;; PreviousTagSize = 11 + 3 = 14
      (is (= [0 0 0 14] (mapv #(bit-and (aget tag %) 0xFF) [14 15 16 17]))))))

(deftest parse-flv-path-test
  (is (= {:stream-key "/live/livestream" :app "live" :name "livestream"}
         (http-flv/parse-flv-path "/live/livestream.flv")))
  (is (nil? (http-flv/parse-flv-path "/live/livestream")))
  (is (nil? (http-flv/parse-flv-path "/onlyone.flv"))))
