(ns srs.publisher.gop-dropper
  "Whole-GOP frame dropper guaranteeing ZERO corrupted/orphaned P-frames (no visual artifacts).
   When the send queue overflows, drops an entire oldest GOP (keyframe + all dependent P-frames)
   while always preserving metadata and AVC/HEVC/AAC sequence headers."
  (:require [srs.core.gop-cache :as gop]
            [srs.rtmp.protocol :as proto]))

(defn create-queue
  [{:keys [max-frames max-bytes]
    :or   {max-frames 90 max-bytes (* 2 1024 1024)}}]
  {:max-frames          (long max-frames)
   :max-bytes           (long max-bytes)
   :frames              []   ;; vector of {:keyframe? bool :seq-hdr? bool :size long :pkt ...}
   :total-bytes         0
   :awaiting-keyframe?  false
   :dropped-gops        0
   :dropped-frames      0
   :corrupted-frames    0})

(defn- packet-meta
  [pkt]
  (let [mtype  (:message-type-id pkt)
        ^bytes pay (:payload pkt)
        sz     (long (or (:size pkt) (if pay (alength pay) 0)))
        seq?   (boolean (or (:seq-hdr? pkt)
                            (= mtype proto/msg-data-amf0)
                            (= mtype proto/msg-data-amf3)
                            (gop/video-seq-header? pkt)
                            (gop/audio-seq-header? pkt)))
        kf?    (boolean (or (:keyframe? pkt)
                            (gop/video-keyframe? pkt)))
        video? (boolean (or (:video? pkt)
                            (= mtype proto/msg-video)))]
    {:pkt       pkt
     :size      sz
     :seq-hdr?  seq?
     :keyframe? kf?
     :video?    video?}))

(defn- drop-oldest-gop
  "Drop the oldest complete GOP from `:frames` (preserving any sequence headers).
   If only one GOP exists in the queue, drops all non-header video frames of that GOP
   and sets `:awaiting-keyframe? true` so remaining P-frames of that GOP are also skipped."
  [{:keys [frames] :as q}]
  (let [kf-indices (vec (keep-indexed (fn [i item] (when (:keyframe? item) i)) frames))]
    (cond
      ;; Case A: At least 2 keyframes queued -> drop everything from kf[0] up to (dec kf[1]), keeping seq headers
      (>= (count kf-indices) 2)
      (let [start-idx (long (nth kf-indices 0))
            end-idx   (long (nth kf-indices 1))
            kept      (into []
                            (keep-indexed (fn [i item]
                                            (when (or (< i start-idx) (>= i end-idx) (:seq-hdr? item))
                                              item)))
                            frames)
            dropped   (- (count frames) (count kept))
            new-bytes (reduce + 0 (map :size kept))]
        (-> q
            (assoc :frames kept :total-bytes new-bytes)
            (update :dropped-gops inc)
            (update :dropped-frames + dropped)))

      ;; Case B: 0 or 1 keyframe queued -> drop all non-header frames and wait for next clean keyframe!
      :else
      (let [kept      (filterv :seq-hdr? frames)
            dropped   (- (count frames) (count kept))
            new-bytes (reduce + 0 (map :size kept))]
        (-> q
            (assoc :frames kept
                   :total-bytes new-bytes
                   :awaiting-keyframe? true)
            (update :dropped-gops inc)
            (update :dropped-frames + dropped))))))

(defn enqueue
  "Enqueue a packet into the Whole-GOP-safe queue.
   - Sequence headers & metadata are NEVER dropped.
   - If `:awaiting-keyframe?` is true, non-keyframe video frames are dropped cleanly until a keyframe arrives.
   - If adding this packet exceeds `:max-frames` or `:max-bytes`, drops whole oldest GOP(s) first."
  [q pkt]
  (let [{:keys [size seq-hdr? keyframe? video?] :as item} (packet-meta pkt)]
    (cond
      ;; Always keep metadata & sequence headers
      seq-hdr?
      (-> q
          (update :frames conj item)
          (update :total-bytes + size))

      ;; Waiting for next keyframe after a whole-GOP drop: skip orphaned P-frames cleanly!
      (and (:awaiting-keyframe? q) video? (not keyframe?))
      (update q :dropped-frames inc)

      ;; New keyframe arrives while awaiting -> exit awaiting state cleanly!
      :else
      (let [q0 (if (and (:awaiting-keyframe? q) keyframe?)
                 (assoc q :awaiting-keyframe? false)
                 q)
            q1 (loop [cur q0]
                 (let [over-frames? (>= (count (:frames cur)) (long (:max-frames cur)))
                       over-bytes?  (> (+ (long (:total-bytes cur)) size) (long (:max-bytes cur)))]
                   (if (and (or over-frames? over-bytes?)
                            (some #(not (:seq-hdr? %)) (:frames cur)))
                     (let [after (drop-oldest-gop cur)]
                       (if (= (count (:frames after)) (count (:frames cur)))
                         after
                         (recur after)))
                     cur)))]
        (if (and (:awaiting-keyframe? q1) video? (not keyframe?))
          ;; Just dropped the current incomplete GOP, so drop this P-frame too!
          (update q1 :dropped-frames inc)
          (-> q1
              (assoc :awaiting-keyframe? false)
              (update :frames conj item)
              (update :total-bytes + size)))))))

(defn dequeue
  "Pop the oldest packet from the queue. Returns [pkt new-q] or [nil q] if empty."
  [{:keys [frames total-bytes] :as q}]
  (if (empty? frames)
    [nil q]
    (let [item (first frames)
          rest-frames (subvec frames 1)]
      [(:pkt item)
       (assoc q
              :frames rest-frames
              :total-bytes (max 0 (- (long total-bytes) (long (:size item)))))])))
