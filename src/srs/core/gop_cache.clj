(ns srs.core.gop-cache
  "SRS-style GOP (Group of Pictures) cache for instant playback startup.
   Caches metadata, video/audio sequence headers (AVC/HEVC/AAC), and the latest GOP."
  (:require [srs.rtmp.protocol :as proto]))

(set! *warn-on-reflection* true)

(defn create-cache
  [{:keys [gop-cache? max-gop-frames]
    :or   {gop-cache? true max-gop-frames 300}}]
  {:enabled?      (boolean gop-cache?)
   :max-frames    (long max-gop-frames)
   :metadata      nil
   :video-seq-hdr nil
   :audio-seq-hdr nil
   :frames        []})

(defn video-seq-header?
  "True if RTMP video payload is an AVC (H.264) or HEVC sequence header."
  [{:keys [message-type-id ^bytes payload]}]
  (and (= message-type-id proto/msg-video)
       (some? payload)
       (>= (alength payload) 2)
       (let [b0         (bit-and (long (aget payload 0)) 0xFF)
             frame-type (unsigned-bit-shift-right b0 4)
             codec-id   (bit-and b0 0x0F)
             pkt-type   (bit-and (long (aget payload 1)) 0xFF)]
         (and (= frame-type 1)
              (or (= codec-id 7) (= codec-id 12))
              (= pkt-type 0)))))

(defn video-keyframe?
  "True if RTMP video payload is a video keyframe (and not a sequence header)."
  [{:keys [message-type-id ^bytes payload] :as pkt}]
  (and (= message-type-id proto/msg-video)
       (some? payload)
       (>= (alength payload) 1)
       (not (video-seq-header? pkt))
       (let [b0         (bit-and (long (aget payload 0)) 0xFF)
             frame-type (unsigned-bit-shift-right b0 4)]
         (= frame-type 1))))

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
    (assoc cache :video-seq-hdr pkt)

    (audio-seq-header? pkt)
    (assoc cache :audio-seq-hdr pkt)

    (not (:enabled? cache))
    cache

    (video-keyframe? pkt)
    (assoc cache :frames [pkt])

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
         :metadata nil
         :video-seq-hdr nil
         :audio-seq-hdr nil
         :frames []))
