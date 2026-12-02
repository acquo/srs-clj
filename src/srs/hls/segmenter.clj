(ns srs.hls.segmenter
  "In-memory HLS live segmenter: produces MPEG-TS (.ts) segments and .m3u8 playlists.
   Supports both H.264/AVC and H.265/HEVC (E-RTMP hvc1 & legacy codec-id 12) + AAC."
  (:require [srs.core.gop-cache :as gop]
            [srs.hls.ts-muxer :as ts]
            [srs.rtmp.protocol :as proto])
  (:import [java.io ByteArrayOutputStream]
           [java.util Locale]))

(set! *warn-on-reflection* true)

(defn create-segmenter
  [stream-name {:keys [hls-enabled? hls-fragment-ms hls-window-size]
                :or   {hls-enabled? true hls-fragment-ms 2000 hls-window-size 5}}]
  (atom {:enabled?     (boolean hls-enabled?)
         :stream-name  stream-name
         :fragment-ms  (long hls-fragment-ms)
         :window-size  (long hls-window-size)
         :video-codec  nil
         :avc-cfg      nil
         :hevc-cfg     nil
         :aac-cfg      nil
         :cc           {:pat 0 :pmt 0 :video 0 :audio 0}
         :current-baos nil
         :seg-start-ts nil
         :last-ts      nil
         :next-seq     0
         :segments     []}))

(defn- start-new-segment-baos
  [state ^long ts-ms]
  (let [baos        (ByteArrayOutputStream. 262144)
        pat-cc      (long (get-in state [:cc :pat] 0))
        pmt-cc      (long (get-in state [:cc :pmt] 0))
        vtype       (if (= :hevc (:video-codec state))
                      ts/stream-type-hevc
                      ts/stream-type-avc)
        ^bytes pat  (ts/build-pat-packet pat-cc)
        ^bytes pmt  (ts/build-pmt-packet pmt-cc vtype)]
    (.write baos pat)
    (.write baos pmt)
    (-> state
        (assoc :current-baos baos
               :seg-start-ts ts-ms
               :last-ts ts-ms)
        (assoc-in [:cc :pat] (bit-and (inc pat-cc) 0x0F))
        (assoc-in [:cc :pmt] (bit-and (inc pmt-cc) 0x0F)))))

(defn- finalize-current-segment
  [state ^long end-ts-ms]
  (let [^ByteArrayOutputStream baos (:current-baos state)
        start-ts (long (or (:seg-start-ts state) end-ts-ms))
        dur-ms   (max 100 (- end-ts-ms start-ts))
        dur-sec  (/ (double dur-ms) 1000.0)
        seq-num  (long (:next-seq state))
        seg      {:seq      seq-num
                  :duration dur-sec
                  :bytes    (.toByteArray baos)}
        win      (long (:window-size state))
        segs     (let [v (conj (:segments state) seg)]
                   (if (> (count v) win)
                     (subvec v (- (count v) win))
                     v))]
    (assoc state
           :segments segs
           :next-seq (inc seq-num)
           :current-baos nil
           :seg-start-ts nil)))

(defn ingest-packet!
  "Feed an RTMP media packet (AVC or HEVC + AAC) into the HLS segmenter."
  [seg-atom {:keys [message-type-id timestamp ^bytes payload] :as pkt}]
  (when (and seg-atom (:enabled? @seg-atom) payload)
    (locking seg-atom
      (let [st    @seg-atom
            ts-ms (long (or timestamp 0))]
        (cond
          (gop/video-seq-header? pkt)
          (let [codec (gop/video-codec pkt)]
            (case codec
              :hevc (when-let [cfg (ts/parse-hevc-config payload)]
                      (reset! seg-atom (assoc st :video-codec :hevc :hevc-cfg cfg)))
              :avc  (when-let [cfg (ts/parse-avc-config payload)]
                      (reset! seg-atom (assoc st :video-codec :avc :avc-cfg cfg)))
              nil))

          (gop/audio-seq-header? pkt)
          (when-let [cfg (ts/parse-aac-config payload)]
            (reset! seg-atom (assoc st :aac-cfg cfg)))

          (= message-type-id proto/msg-video)
          (let [codec (or (gop/video-codec pkt) (:video-codec st))]
            (when (or (= codec :avc) (= codec :hevc))
              (let [kf? (gop/video-keyframe? pkt)
                    st0 (assoc st :video-codec codec)
                    st1 (cond
                          (and kf? (some? (:current-baos st0))
                               (>= (- ts-ms ^long (:seg-start-ts st0)) ^long (:fragment-ms st0)))
                          (-> st0
                              (finalize-current-segment ts-ms)
                              (start-new-segment-baos ts-ms))

                          (and kf? (nil? (:current-baos st0)))
                          (start-new-segment-baos st0 ts-ms)

                          :else st0)]
                (when-let [^ByteArrayOutputStream baos (:current-baos st1)]
                  (let [es  (if (= codec :hevc)
                              (ts/hevc-rtmp->annex-b payload (:hevc-cfg st1) kf?)
                              (ts/avc-rtmp->annex-b payload (:avc-cfg st1) kf?))
                        cts (if (= codec :hevc)
                              (ts/read-hevc-cts payload)
                              (ts/read-avc-cts payload))]
                    (when es
                      (let [dts90  (* ts-ms 90)
                            pts90  (* (+ ts-ms cts) 90)
                            pes    (ts/build-pes 0xE0 es pts90 dts90 true)
                            vcc    (long (get-in st1 [:cc :video] 0))
                            new-cc (ts/packetize-pes! baos ts/pid-video vcc pes kf? dts90)]
                        (reset! seg-atom
                                (-> st1
                                    (assoc :last-ts ts-ms)
                                    (assoc-in [:cc :video] new-cc))))))))))

          (= message-type-id proto/msg-audio)
          (when (and (some? (:current-baos st)) (some? (:aac-cfg st)))
            (when-let [adts (ts/aac-rtmp->adts payload (:aac-cfg st))]
              (let [^ByteArrayOutputStream baos (:current-baos st)
                    pts90  (* ts-ms 90)
                    pes    (ts/build-pes 0xC0 adts pts90 pts90 false)
                    acc    (long (get-in st [:cc :audio] 0))
                    new-cc (ts/packetize-pes! baos ts/pid-audio acc pes false 0)]
                (reset! seg-atom
                        (-> st
                            (assoc :last-ts ts-ms)
                            (assoc-in [:cc :audio] new-cc))))))

          :else nil)))))

(defn render-m3u8
  "Render an HLS v3 media playlist string, or nil if no completed segments exist yet."
  [seg-atom]
  (when seg-atom
    (let [{:keys [stream-name segments]} @seg-atom]
      (when (seq segments)
        (let [target-dur (long (Math/ceil (reduce max 1.0 (map :duration segments))))
              media-seq  (:seq (first segments))
              sb         (StringBuilder.)]
          (.append sb "#EXTM3U\n")
          (.append sb "#EXT-X-VERSION:3\n")
          (.append sb (str "#EXT-X-TARGETDURATION:" target-dur "\n"))
          (.append sb (str "#EXT-X-MEDIA-SEQUENCE:" media-seq "\n"))
          (doseq [{:keys [seq duration]} segments]
            (.append sb (String/format Locale/US "#EXTINF:%.3f,\n" (object-array [(double duration)])))
            (.append sb (str stream-name "-" seq ".ts\n")))
          (.toString sb))))))

(defn get-segment-bytes
  "Retrieve raw MPEG-TS bytes for a segment sequence number, or nil if not found."
  ^bytes [seg-atom ^long seq-num]
  (when seg-atom
    (some (fn [seg]
            (when (= (long (:seq seg)) seq-num)
              (:bytes seg)))
          (:segments @seg-atom))))

(defn hls-summary
  "Return a lightweight inspection map for nREPL / HTTP API."
  [seg-atom]
  (when seg-atom
    (let [{:keys [enabled? stream-name fragment-ms window-size next-seq segments video-codec avc-cfg hevc-cfg aac-cfg]} @seg-atom]
      {:enabled?       enabled?
       :stream-name    stream-name
       :video-codec    video-codec
       :fragment-ms    fragment-ms
       :window-size    window-size
       :has-avc-cfg?   (some? avc-cfg)
       :has-hevc-cfg?  (some? hevc-cfg)
       :has-aac-cfg?   (some? aac-cfg)
       :next-seq       next-seq
       :segment-count  (count segments)
       :segment-seqs   (mapv :seq segments)})))

(defn clear!
  [seg-atom]
  (when seg-atom
    (locking seg-atom
      (swap! seg-atom assoc
             :video-codec nil
             :avc-cfg nil
             :hevc-cfg nil
             :aac-cfg nil
             :current-baos nil
             :seg-start-ts nil
             :last-ts nil
             :segments []))))
