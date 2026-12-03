(ns srs.srt.ts-demuxer
  "Pure Clojure 188-byte MPEG-TS demuxer for SRT ingest -> FLV/RTMP packets.
   Parses PAT -> PMT -> H.264 (0x1B) Annex-B PES & AAC ADTS (0x0F) PES into
   RTMP/FLV AVC/AAC sequence headers and media tags ready for srs.core.hub/broadcast!."
  (:require [srs.publisher.mf-encoder :as enc]
            [srs.rtmp.protocol :as proto])
  (:import [java.io ByteArrayOutputStream]))

(set! *warn-on-reflection* true)

(def ^:const ts-packet-size 188)
(def ^:const stream-type-h264 0x1B)
(def ^:const stream-type-aac  0x0F)

(defn create-demuxer
  "Create a stateful MPEG-TS demuxer atom."
  []
  (atom {:pmt-pid        nil
         :video-pid      nil
         :audio-pid      nil
         :video-pes      (ByteArrayOutputStream.)
         :audio-pes      (ByteArrayOutputStream.)
         :sent-vid-seq?  false
         :sent-aud-seq?  false
         :base-pts-ms    nil}))

(defn- u8 ^long [^bytes b ^long i]
  (bit-and 0xFF (long (aget b i))))

(defn- parse-pts-33
  "Parse 5-byte MPEG-TS PES PTS/DTS field (90kHz) and return milliseconds."
  ^long [^bytes b ^long off]
  (let [b0 (u8 b off)
        b1 (u8 b (+ off 1))
        b2 (u8 b (+ off 2))
        b3 (u8 b (+ off 3))
        b4 (u8 b (+ off 4))
        pts (bit-or (bit-shift-left (bit-and b0 0x0E) 29)
                    (bit-shift-left b1 22)
                    (bit-shift-left (bit-and b2 0xFE) 14)
                    (bit-shift-left b3 7)
                    (unsigned-bit-shift-right b4 1))]
    (quot pts 90)))

(defn- parse-pes
  "Extract {:pts-ms :payload ^bytes} from a complete PES packet byte[]."
  [^bytes pes]
  (let [n (alength pes)]
    (when (and (>= n 9)
               (= 0 (u8 pes 0))
               (= 0 (u8 pes 1))
               (= 1 (u8 pes 2)))
      (let [flags     (u8 pes 7)
            hdr-len   (u8 pes 8)
            data-off  (+ 9 hdr-len)
            has-pts?  (not= 0 (bit-and flags 0x80))
            pts-ms    (if (and has-pts? (>= n 14))
                        (parse-pts-33 pes 9)
                        0)]
        (when (<= data-off n)
          (let [plen (- n data-off)
                out  (byte-array plen)]
            (System/arraycopy pes data-off out 0 plen)
            {:pts-ms pts-ms :payload out}))))))

(defn- adts->flv-aac-packets
  "Parse one or more ADTS AAC frames in `data` into FLV AAC sequence header + raw AAC tags."
  [^bytes data ^long ts-ms sent-aud-seq?]
  (let [n (alength data)]
    (loop [off 0 seq-sent? sent-aud-seq? out []]
      (if (< (- n off) 7)
        {:packets out :sent-aud-seq? seq-sent?}
        (let [b0 (u8 data off)
              b1 (u8 data (+ off 1))]
          (if (and (= b0 0xFF) (= (bit-and b1 0xF0) 0xF0))
            (let [prot-abs? (= 1 (bit-and b1 0x01))
                  hdr-len   (if prot-abs? 7 9)
                  b2        (u8 data (+ off 2))
                  b3        (u8 data (+ off 3))
                  b4        (u8 data (+ off 4))
                  b5        (u8 data (+ off 5))
                  profile   (inc (unsigned-bit-shift-right b2 6)) ;; 2 = AAC-LC
                  sf-idx    (bit-and 0x0F (unsigned-bit-shift-right b2 2))
                  ch-cfg    (bit-or (bit-shift-left (bit-and b2 0x01) 2)
                                    (unsigned-bit-shift-right b3 6))
                  frame-len (bit-or (bit-shift-left (bit-and b3 0x03) 11)
                                    (bit-shift-left b4 3)
                                    (unsigned-bit-shift-right b5 5))
                  raw-len   (- frame-len hdr-len)]
              (if (and (> frame-len hdr-len) (<= (+ off frame-len) n))
                (let [out1 (if-not seq-sent?
                             (let [asc0 (bit-or (bit-shift-left profile 3)
                                                (unsigned-bit-shift-right sf-idx 1))
                                   asc1 (bit-or (bit-shift-left (bit-and sf-idx 0x01) 7)
                                                (bit-shift-left ch-cfg 3))
                                   sh   (byte-array [(unchecked-byte 0xAF) 0
                                                     (unchecked-byte asc0) (unchecked-byte asc1)])]
                               (conj out {:message-type-id proto/msg-audio
                                          :timestamp       0
                                          :payload         sh}))
                             out)
                      tag  (byte-array (+ 2 raw-len))]
                  (aset-byte tag 0 (unchecked-byte 0xAF))
                  (aset-byte tag 1 (byte 0x01))
                  (System/arraycopy data (+ off hdr-len) tag 2 raw-len)
                  (recur (+ off frame-len) true
                         (conj out1 {:message-type-id proto/msg-audio
                                     :timestamp       ts-ms
                                     :payload         tag})))
                {:packets out :sent-aud-seq? seq-sent?}))
            (recur (inc off) seq-sent? out)))))))

(defn- flush-video-pes!
  [demuxer]
  (let [st  @demuxer
        ^ByteArrayOutputStream bos (:video-pes st)
        raw (.toByteArray bos)]
    (.reset bos)
    (if (zero? (alength raw))
      []
      (if-let [{:keys [pts-ms ^bytes payload]} (parse-pes raw)]
        (let [base-ms (or (:base-pts-ms st)
                          (do (swap! demuxer assoc :base-pts-ms pts-ms) pts-ms))
              rel-ms  (max 0 (- (long pts-ms) (long base-ms)))
              {:keys [seq-hdr frame]} (enc/annex-b->flv-avc payload)
              pkts    (cond-> []
                        (and seq-hdr (not (:sent-vid-seq? @demuxer)))
                        (conj {:message-type-id proto/msg-video :timestamp 0 :payload seq-hdr})
                        frame
                        (conj {:message-type-id proto/msg-video :timestamp rel-ms :payload frame}))]
          (when (and seq-hdr (not (:sent-vid-seq? @demuxer)))
            (swap! demuxer assoc :sent-vid-seq? true))
          pkts)
        []))))

(defn- flush-audio-pes!
  [demuxer]
  (let [st  @demuxer
        ^ByteArrayOutputStream bos (:audio-pes st)
        raw (.toByteArray bos)]
    (.reset bos)
    (if (zero? (alength raw))
      []
      (if-let [{:keys [pts-ms ^bytes payload]} (parse-pes raw)]
        (let [base-ms (or (:base-pts-ms st)
                          (do (swap! demuxer assoc :base-pts-ms pts-ms) pts-ms))
              rel-ms  (max 0 (- (long pts-ms) (long base-ms)))
              {:keys [packets sent-aud-seq?]} (adts->flv-aac-packets payload rel-ms (:sent-aud-seq? @demuxer))]
          (when (and sent-aud-seq? (not (:sent-aud-seq? @demuxer)))
            (swap! demuxer assoc :sent-aud-seq? true))
          packets)
        []))))

(defn- parse-pat!
  [demuxer ^bytes pkt ^long off ^long end]
  (when (< (+ off 12) end)
    (let [ptr   (u8 pkt off)
          sec   (+ off 1 ptr)
          sec-l (bit-and 0x0FFF (bit-or (bit-shift-left (u8 pkt (+ sec 1)) 8)
                                        (u8 pkt (+ sec 2))))
          p-off (+ sec 8)
          p-end (min end (+ sec 3 sec-l -4))]
      (loop [i p-off]
        (when (<= (+ i 4) p-end)
          (let [prog-num (bit-or (bit-shift-left (u8 pkt i) 8) (u8 pkt (+ i 1)))
                pid      (bit-and 0x1FFF (bit-or (bit-shift-left (u8 pkt (+ i 2)) 8) (u8 pkt (+ i 3))))]
            (if (pos? prog-num)
              (swap! demuxer assoc :pmt-pid pid)
              (recur (+ i 4)))))))))

(defn- parse-pmt!
  [demuxer ^bytes pkt ^long off ^long end]
  (when (< (+ off 14) end)
    (let [ptr      (u8 pkt off)
          sec      (+ off 1 ptr)
          sec-l    (bit-and 0x0FFF (bit-or (bit-shift-left (u8 pkt (+ sec 1)) 8)
                                           (u8 pkt (+ sec 2))))
          prog-len (bit-and 0x0FFF (bit-or (bit-shift-left (u8 pkt (+ sec 10)) 8)
                                           (u8 pkt (+ sec 11))))
          es-off   (+ sec 12 prog-len)
          es-end   (min end (+ sec 3 sec-l -4))]
      (loop [i es-off]
        (when (<= (+ i 5) es-end)
          (let [stype  (u8 pkt i)
                es-pid (bit-and 0x1FFF (bit-or (bit-shift-left (u8 pkt (+ i 1)) 8) (u8 pkt (+ i 2))))
                es-len (bit-and 0x0FFF (bit-or (bit-shift-left (u8 pkt (+ i 3)) 8) (u8 pkt (+ i 4))))]
            (cond
              (= stype stream-type-h264) (swap! demuxer assoc :video-pid es-pid)
              (= stype stream-type-aac)  (swap! demuxer assoc :audio-pid es-pid))
            (recur (+ i 5 es-len))))))))

(defn feed-ts-bytes!
  "Feed one or more 188-byte MPEG-TS packets (e.g. a 1316-byte SRT payload) into `demuxer`.
   Returns a vector of RTMP/FLV packets {:message-type-id :timestamp :payload}."
  [demuxer ^bytes data]
  (let [n (alength data)]
    (loop [off 0 out []]
      (if (> (+ off ts-packet-size) n)
        out
        (if (not= 0x47 (u8 data off))
          (recur (inc off) out)
          (let [b1        (u8 data (+ off 1))
                b2        (u8 data (+ off 2))
                b3        (u8 data (+ off 3))
                pusi?     (not= 0 (bit-and b1 0x40))
                pid       (bit-and 0x1FFF (bit-or (bit-shift-left b1 8) b2))
                has-af?   (not= 0 (bit-and b3 0x20))
                has-pay?  (not= 0 (bit-and b3 0x10))
                pay-off   (if has-af?
                            (+ off 5 (u8 data (+ off 4)))
                            (+ off 4))
                pkt-end   (+ off ts-packet-size)
                st        @demuxer
                emitted
                (if (and has-pay? (< pay-off pkt-end))
                  (cond
                    (= pid 0)
                    (do (when pusi? (parse-pat! demuxer data pay-off pkt-end)) [])

                    (and (:pmt-pid st) (= pid (:pmt-pid st)))
                    (do (when pusi? (parse-pmt! demuxer data pay-off pkt-end)) [])

                    (and (:video-pid st) (= pid (:video-pid st)))
                    (let [flushed (if pusi? (flush-video-pes! demuxer) [])]
                      (.write ^ByteArrayOutputStream (:video-pes @demuxer)
                              data (int pay-off) (int (- pkt-end pay-off)))
                      flushed)

                    (and (:audio-pid st) (= pid (:audio-pid st)))
                    (let [flushed (if pusi? (flush-audio-pes! demuxer) [])]
                      (.write ^ByteArrayOutputStream (:audio-pes @demuxer)
                              data (int pay-off) (int (- pkt-end pay-off)))
                      flushed)

                    :else [])
                  [])]
            (recur pkt-end (into out emitted))))))))
