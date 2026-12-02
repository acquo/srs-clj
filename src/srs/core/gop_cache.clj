(ns srs.core.gop-cache
  "SRS-style GOP (Group of Pictures) cache for instant playback startup.
   Supports both legacy FLV/RTMP (AVC/H.264, legacy HEVC codec-id 12, AAC)
   and Enhanced RTMP (E-RTMP IsExHeader + FourCC hvc1/av01/vp09)."
  (:require [srs.rtmp.protocol :as proto])
  (:import [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(def ^:const ertmp-pkt-seq-start      0)
(def ^:const ertmp-pkt-coded-frames   1)
(def ^:const ertmp-pkt-seq-end        2)
(def ^:const ertmp-pkt-coded-frames-x 3)

(defn create-cache
  [{:keys [gop-cache? max-gop-frames]
    :or   {gop-cache? true max-gop-frames 300}}]
  {:enabled?      (boolean gop-cache?)
   :max-frames    (long max-gop-frames)
   :video-codec   nil
   :metadata      nil
   :video-seq-hdr nil
   :audio-seq-hdr nil
   :frames        []})

(defn ex-video-header?
  "True if RTMP video payload uses Enhanced RTMP (E-RTMP) extended header (bit 7 = 1)."
  [{:keys [message-type-id ^bytes payload]}]
  (and (= message-type-id proto/msg-video)
       (some? payload)
       (>= (alength payload) 5)
       (not= 0 (bit-and (long (aget payload 0)) 0x80))))

(defn video-fourcc
  "Extract 4-byte ASCII FourCC string (e.g. \"hvc1\", \"av01\", \"vp09\") from an E-RTMP video packet."
  [{:keys [^bytes payload] :as pkt}]
  (when (ex-video-header? pkt)
    (String. payload 1 4 StandardCharsets/US_ASCII)))

(defn video-codec
  "Identify the video codec keyword (:avc, :hevc, :av1, :vp9, or nil) of a video packet."
  [{:keys [message-type-id ^bytes payload] :as pkt}]
  (when (and (= message-type-id proto/msg-video)
             (some? payload)
             (>= (alength payload) 1))
    (if (ex-video-header? pkt)
      (case (video-fourcc pkt)
        "hvc1" :hevc
        "av01" :av1
        "vp09" :vp9
        nil)
      (let [codec-id (bit-and (long (aget payload 0)) 0x0F)]
        (case codec-id
          7  :avc
          12 :hevc
          nil)))))

(defn video-seq-header?
  "True if RTMP video payload is a sequence header (legacy AVC/HEVC or E-RTMP SequenceStart)."
  [{:keys [message-type-id ^bytes payload] :as pkt}]
  (and (= message-type-id proto/msg-video)
       (some? payload)
       (if (ex-video-header? pkt)
         (let [b0       (bit-and (long (aget payload 0)) 0xFF)
               pkt-type (bit-and b0 0x0F)]
           (= pkt-type ertmp-pkt-seq-start))
         (and (>= (alength payload) 2)
              (let [b0         (bit-and (long (aget payload 0)) 0xFF)
                    frame-type (unsigned-bit-shift-right b0 4)
                    codec-id   (bit-and b0 0x0F)
                    pkt-type   (bit-and (long (aget payload 1)) 0xFF)]
                (and (= frame-type 1)
                     (or (= codec-id 7) (= codec-id 12))
                     (= pkt-type 0)))))))

(defn video-keyframe?
  "True if RTMP video payload is a video keyframe (and not a sequence header)."
  [{:keys [message-type-id ^bytes payload] :as pkt}]
  (and (= message-type-id proto/msg-video)
       (some? payload)
       (>= (alength payload) 1)
       (not (video-seq-header? pkt))
       (if (ex-video-header? pkt)
         (let [b0         (bit-and (long (aget payload 0)) 0xFF)
               frame-type (bit-and (unsigned-bit-shift-right b0 4) 0x07)
               pkt-type   (bit-and b0 0x0F)]
           (and (= frame-type 1)
                (or (= pkt-type ertmp-pkt-coded-frames)
                    (= pkt-type ertmp-pkt-coded-frames-x))))
         (let [b0         (bit-and (long (aget payload 0)) 0xFF)
               frame-type (unsigned-bit-shift-right b0 4)]
           (= frame-type 1)))))

(defn audio-seq-header?
  "True if RTMP audio payload is an AAC sequence header."
  [{:keys [message-type-id ^bytes payload]}]
  (and (= message-type-id proto/msg-audio)
       (some? payload)
       (>= (alength payload) 2)
       (let [b0           (bit-and (long (aget payload 0)) 0xFF)
             sound-format (unsigned-bit-shift-right b0 4)
             aac-pkt-type (bit-and (long (aget payload 1)) 0xFF)]
         (and (= sound-format 10)
              (= aac-pkt-type 0)))))

(defn update-cache
  "Return an updated GOP cache after observing an incoming media/metadata packet."
  [cache {:keys [message-type-id] :as pkt}]
  (cond
    (or (= message-type-id proto/msg-data-amf0)
        (= message-type-id proto/msg-data-amf3))
    (assoc cache :metadata pkt)

    (video-seq-header? pkt)
    (assoc cache
           :video-seq-hdr pkt
           :video-codec (or (video-codec pkt) (:video-codec cache)))

    (audio-seq-header? pkt)
    (assoc cache :audio-seq-hdr pkt)

    (not (:enabled? cache))
    cache

    (video-keyframe? pkt)
    (assoc cache
           :frames [pkt]
           :video-codec (or (video-codec pkt) (:video-codec cache)))

    (and (or (= message-type-id proto/msg-video)
             (= message-type-id proto/msg-audio))
         (seq (:frames cache))
         (< (count (:frames cache)) ^long (:max-frames cache)))
    (update cache :frames conj pkt)

    :else
    cache))

(defn replay-packets
  "Return the ordered vector of cached packets to send to a newly connected player."
  [{:keys [enabled? metadata video-seq-hdr audio-seq-hdr frames]}]
  (cond-> []
    metadata      (conj metadata)
    video-seq-hdr (conj video-seq-hdr)
    audio-seq-hdr (conj audio-seq-hdr)
    (and enabled? (seq frames)) (into frames)))

(defn clear-cache
  "Reset GOP cache state when publisher disconnects."
  [cache]
  (assoc cache
         :video-codec nil
         :metadata nil
         :video-seq-hdr nil
         :audio-seq-hdr nil
         :frames []))
