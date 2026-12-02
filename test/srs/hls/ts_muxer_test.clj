(ns srs.hls.ts-muxer-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [srs.hls.segmenter :as seg]
            [srs.hls.ts-muxer :as ts]
            [srs.http.flv :as http-flv]
            [srs.rtmp.protocol :as proto]))

(deftest pat-and-pmt-packets-test
  (testing "PAT and PMT are strictly 188 bytes starting with sync byte 0x47"
    (let [pat (ts/build-pat-packet 0)
          pmt (ts/build-pmt-packet 0)]
      (is (= 188 (alength pat)))
      (is (= 188 (alength pmt)))
      (is (= 0x47 (bit-and (aget pat 0) 0xFF)))
      (is (= 0x47 (bit-and (aget pmt 0) 0xFF))))))

(deftest aac-adts-conversion-test
  (testing "Parse AAC-LC 44100Hz mono AudioSpecificConfig (0x12 0x08) and wrap raw AAC in 7-byte ADTS"
    ;; AAC-LC (obj=2 -> profile=1), 44100Hz (idx=4), mono (ch=1): 0x12 0x08
    (let [seq-hdr (byte-array (map unchecked-byte [0xAF 0x00 0x12 0x08]))
          cfg     (ts/parse-aac-config seq-hdr)
          raw-pkt (byte-array (map unchecked-byte [0xAF 0x01 0xDE 0xAD 0xBE]))
          adts    (ts/aac-rtmp->adts raw-pkt cfg)]
      (is (= {:profile 1 :sample-rate-idx 4 :channel-cfg 1} cfg))
      (is (= (+ 7 3) (alength adts)))
      (is (= 0xFF (bit-and (aget adts 0) 0xFF)))
      (is (= 0xF1 (bit-and (aget adts 1) 0xFF))))))

(deftest hls-segmenter-and-routes-test
  (testing "HLS segmenter rolls a .ts segment on keyframe after fragment-ms and renders valid m3u8"
    (let [s (seg/create-segmenter "demo" {:hls-enabled? true :hls-fragment-ms 1000 :hls-window-size 3})
          ;; Minimal AVCDecoderConfigurationRecord with 1 SPS (3 bytes) and 1 PPS (2 bytes)
          avc-seq (byte-array (map unchecked-byte
                                   [0x17 0x00 0x00 0x00 0x00
                                    0x01 0x42 0x00 0x1E 0xFF
                                    0xE1 0x00 0x03 0x67 0x42 0x00
                                    0x01 0x00 0x02 0x68 0xCE]))
          aac-seq (byte-array (map unchecked-byte [0xAF 0x00 0x12 0x08]))
          ;; Keyframe with 1 4-byte length-prefixed NALU (4 bytes payload)
          kf      (byte-array (map unchecked-byte [0x17 0x01 0x00 0x00 0x00 0x00 0x00 0x00 0x04 0x65 0x88 0x84 0x00]))
          aud     (byte-array (map unchecked-byte [0xAF 0x01 0x11 0x22 0x33]))]
      (seg/ingest-packet! s {:message-type-id proto/msg-video :timestamp 0 :payload avc-seq})
      (seg/ingest-packet! s {:message-type-id proto/msg-audio :timestamp 0 :payload aac-seq})
      (seg/ingest-packet! s {:message-type-id proto/msg-video :timestamp 0 :payload kf})
      (seg/ingest-packet! s {:message-type-id proto/msg-audio :timestamp 23 :payload aud})
      ;; Still building segment 0
      (is (nil? (seg/render-m3u8 s)))
      ;; Keyframe at 1500ms (>= 1000ms) finalizes segment 0 and starts segment 1
      (seg/ingest-packet! s {:message-type-id proto/msg-video :timestamp 1500 :payload kf})
      (let [m3u8  (seg/render-m3u8 s)
            seg0  (seg/get-segment-bytes s 0)]
        (is (some? m3u8))
        (is (str/includes? m3u8 "#EXTM3U"))
        (is (str/includes? m3u8 "demo-0.ts"))
        (is (some? seg0))
        (is (zero? (mod (alength seg0) 188)))
        (is (= 0x47 (bit-and (aget seg0 0) 0xFF))))))

  (testing "HLS path parsers"
    (is (= {:stream-key "/live/demo" :app "live" :name "demo"}
           (http-flv/parse-m3u8-path "/live/demo.m3u8")))
    (is (= {:stream-key "/live/demo" :app "live" :name "demo" :seq 12}
           (http-flv/parse-ts-path "/live/demo-12.ts")))
    (is (= {:stream-key "/live/my-stream" :app "live" :name "my-stream" :seq 3}
           (http-flv/parse-ts-path "/live/my-stream-3.ts")))))
