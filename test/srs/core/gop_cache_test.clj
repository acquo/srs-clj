(ns srs.core.gop-cache-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.core.gop-cache :as gop]
            [srs.rtmp.protocol :as proto]))

(defn- pkt [mtype ts bytes-vec]
  {:message-type-id mtype
   :timestamp ts
   :payload (byte-array (map unchecked-byte bytes-vec))})

(deftest gop-cache-sequence-headers-and-keyframe-reset-test
  (testing "Caches metadata, AVC/AAC sequence headers, and resets GOP on new keyframe"
    (let [meta-pkt  (pkt proto/msg-data-amf0 0 [0x02 0x00 0x02 0x6f 0x6b])
          avc-seq   (pkt proto/msg-video 0 [0x17 0x00 0x00 0x00 0x00])
          aac-seq   (pkt proto/msg-audio 0 [0xAF 0x00 0x11 0x90])
          kf-1      (pkt proto/msg-video 100 [0x17 0x01 0x00 0x00 0x00 0xAA])
          pf-1      (pkt proto/msg-video 133 [0x27 0x01 0x00 0x00 0x00 0xBB])
          aud-1     (pkt proto/msg-audio 140 [0xAF 0x01 0xCC])
          kf-2      (pkt proto/msg-video 2000 [0x17 0x01 0x00 0x00 0x00 0xDD])
          c1        (reduce gop/update-cache
                            (gop/create-cache {:gop-cache? true :max-gop-frames 100})
                            [meta-pkt avc-seq aac-seq kf-1 pf-1 aud-1])
          c2        (gop/update-cache c1 kf-2)]
      (is (gop/video-seq-header? avc-seq))
      (is (not (gop/video-keyframe? avc-seq)))
      (is (gop/audio-seq-header? aac-seq))
      (is (gop/video-keyframe? kf-1))
      (is (not (gop/video-keyframe? pf-1)))
      ;; Before second keyframe: metadata + avc-seq + aac-seq + [kf-1 pf-1 aud-1]
      (is (= [meta-pkt avc-seq aac-seq kf-1 pf-1 aud-1] (gop/replay-packets c1)))
      ;; After second keyframe: GOP resets to [kf-2], headers preserved
      (is (= [meta-pkt avc-seq aac-seq kf-2] (gop/replay-packets c2))))))

(deftest ertmp-hevc-gop-cache-test
  (testing "Enhanced RTMP (IsExHeader + FourCC 'hvc1') SequenceStart, CodedFrames, and CodedFramesX"
    (let [;; Byte 0: 0x90 = IsExHeader(1) | FrameType=1(KeyFrame) | PacketType=0(SequenceStart)
          ;; Bytes 1..4: 'h' 'v' 'c' '1'
          hevc-seq (pkt proto/msg-video 0 [0x90 0x68 0x76 0x63 0x31 0x01 0x02])
          ;; 0x93 = IsExHeader(1) | FrameType=1(KeyFrame) | PacketType=3(CodedFramesX)
          hevc-kf  (pkt proto/msg-video 100 [0x93 0x68 0x76 0x63 0x31 0xAA 0xBB])
          ;; 0xA1 = IsExHeader(1) | FrameType=2(InterFrame) | PacketType=1(CodedFrames)
          hevc-pf  (pkt proto/msg-video 133 [0xA1 0x68 0x76 0x63 0x31 0x00 0x00 0x00 0xCC])
          cache    (reduce gop/update-cache
                           (gop/create-cache {:gop-cache? true :max-gop-frames 100})
                           [hevc-seq hevc-kf hevc-pf])]
      (is (gop/ex-video-header? hevc-seq))
      (is (= "hvc1" (gop/video-fourcc hevc-seq)))
      (is (= :hevc (gop/video-codec hevc-seq)))
      (is (gop/video-seq-header? hevc-seq))
      (is (not (gop/video-keyframe? hevc-seq)))
      (is (gop/video-keyframe? hevc-kf))
      (is (not (gop/video-keyframe? hevc-pf)))
      (is (= :hevc (:video-codec cache)))
      (is (= [hevc-seq hevc-kf hevc-pf] (gop/replay-packets cache))))))
