(ns srs.publisher.publisher-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.publisher.mf-encoder :as enc]
            [srs.publisher.screen :as screen]
            [srs.rtmp.client :as rtmp]))

(deftest parse-rtmp-url-test
  (is (= {:host "127.0.0.1" :port 19350 :app "live" :stream "screen?token=abc" :tc-url "rtmp://127.0.0.1:19350/live"}
         (rtmp/parse-rtmp-url "rtmp://127.0.0.1:19350/live/screen?token=abc")))
  (is (= {:host "example.com" :port 1935 :app "app" :stream "s1" :tc-url "rtmp://example.com/app"}
         (rtmp/parse-rtmp-url "rtmp://example.com/app/s1"))))

(deftest annex-b-to-flv-avc-test
  (testing "Splits Annex-B SPS/PPS/IDR into FLV AVC Sequence Header and AVCC Keyframe packet"
    (let [annex-b (byte-array (map unchecked-byte
                                   [0x00 0x00 0x00 0x01 0x67 0x42 0x00 0x1E 0xAA
                                    0x00 0x00 0x00 0x01 0x68 0xCE 0x3C 0x80
                                    0x00 0x00 0x01 0x65 0x88 0x84 0x01 0x02]))
          nalus   (enc/split-annex-b-nalus annex-b)
          {:keys [seq-hdr frame keyframe?]} (enc/annex-b->flv-avc annex-b)]
      (is (= 3 (count nalus)))
      (is (true? keyframe?))
      (is (some? seq-hdr))
      ;; SeqHdr starts with 0x17 0x00 ... and AVCDecoderConfigurationRecord version 0x01
      (is (= 0x17 (bit-and (aget ^bytes seq-hdr 0) 0xFF)))
      (is (= 0x00 (bit-and (aget ^bytes seq-hdr 1) 0xFF)))
      (is (= 0x01 (bit-and (aget ^bytes seq-hdr 5) 0xFF)))
      ;; Frame starts with 0x17 0x01 0x00 0x00 0x00 followed by 4-byte NALU length (5)
      (is (= 0x17 (bit-and (aget ^bytes frame 0) 0xFF)))
      (is (= 0x01 (bit-and (aget ^bytes frame 1) 0xFF)))
      (is (= 5 (bit-and (aget ^bytes frame 8) 0xFF))))))

(deftest bgra-to-nv12-test
  (testing "Converts 4x4 pure white BGRA into valid NV12 dimensions and luma/chroma values"
    (let [bgra (byte-array (repeat (* 4 4 4) (unchecked-byte 255)))
          nv12 (byte-array (quot (* 4 4 3) 2))
          out  (screen/bgra->nv12! bgra 4 4 nv12)]
      (is (= 24 (alength out)))
      ;; White Y ≈ 235, U ≈ 128, V ≈ 128
      (is (= 235 (bit-and (aget out 0) 0xFF)))
      (is (= 128 (bit-and (aget out 16) 0xFF)))
      (is (= 128 (bit-and (aget out 17) 0xFF))))))
