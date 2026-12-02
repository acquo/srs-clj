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

(deftest ertmp-hevc-ts-muxer-and-hls-test
  (testing "Parse E-RTMP HEVCDecoderConfigurationRecord, build HEVC PMT (0x24), and mux HLS segment"
    (let [pmt-hevc (ts/build-pmt-packet 0 ts/stream-type-hevc)
          ;; 5-byte E-RTMP SequenceStart ('hvc1') + 23-byte HEVCDecoderConfigurationRecord header
          ;; + 3 arrays: VPS (type 32, 3 bytes), SPS (type 33, 3 bytes), PPS (type 34, 2 bytes)
          hevc-seq (byte-array
                    (map unchecked-byte
                         (concat
                          [0x90 0x68 0x76 0x63 0x31]
                          (repeat 21 0x00)
                          [0xFF ;; lengthSizeMinusOne = 3 -> 4 bytes
                           0x03 ;; numOfArrays = 3
                           32 0x00 0x01 0x00 0x03 0x40 0x01 0x0C
                           33 0x00 0x01 0x00 0x03 0x42 0x01 0x01
                           34 0x00 0x01 0x00 0x02 0x44 0x01])))
          cfg      (ts/parse-hevc-config hevc-seq)
          ;; E-RTMP CodedFramesX (0x93) keyframe with 1 4-byte length-prefixed IDR NALU
          kf-x     (byte-array (map unchecked-byte [0x93 0x68 0x76 0x63 0x31 0x00 0x00 0x00 0x04 0x26 0x01 0xAF 0x00]))
          ;; E-RTMP CodedFrames (0x91) with CTS = 33ms
          kf-cts   (byte-array (map unchecked-byte [0x91 0x68 0x76 0x63 0x31 0x00 0x00 0x21 0x00 0x00 0x00 0x04 0x26 0x01 0xAF 0x00]))
          s        (seg/create-segmenter "hevc-demo" {:hls-enabled? true :hls-fragment-ms 1000 :hls-window-size 3})]
      (is (= 0x24 (bit-and (aget pmt-hevc 17) 0xFF)))
      (is (= 4 (:nal-len-size cfg)))
      (is (= 3 (count (:param-sets cfg))))
      (is (= 0 (ts/read-hevc-cts kf-x)))
      (is (= 33 (ts/read-hevc-cts kf-cts)))
      (seg/ingest-packet! s {:message-type-id proto/msg-video :timestamp 0 :payload hevc-seq})
      (seg/ingest-packet! s {:message-type-id proto/msg-video :timestamp 0 :payload kf-x})
      (seg/ingest-packet! s {:message-type-id proto/msg-video :timestamp 1200 :payload kf-cts})
      (let [summary (seg/hls-summary s)
            seg0    (seg/get-segment-bytes s 0)]
        (is (= :hevc (:video-codec summary)))
        (is (true? (:has-hevc-cfg? summary)))
        (is (some? seg0))
        (is (zero? (mod (alength seg0) 188)))))))
