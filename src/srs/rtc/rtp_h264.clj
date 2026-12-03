(ns srs.rtc.rtp-h264
  "Pure Clojure RFC 6184 H.264 RTP Packetizer (for WHEP Play) and Depacketizer (for WHIP Publish).
   Supports Single NALU, STAP-A (24), and FU-A (28) fragmentation/reassembly."
  (:require [srs.hls.ts-muxer :as ts-mux]
            [srs.publisher.mf-encoder :as enc]
            [srs.rtmp.protocol :as proto])
  (:import [java.io ByteArrayOutputStream]
           [java.util Arrays]))

(set! *warn-on-reflection* true)

(def ^:const max-rtp-payload 1180)

(defn rtp-packet?
  "Per RFC 5764 / RFC 7983 demux: first byte in 128..191 indicates RTP/RTCP."
  [^bytes buf ^long len]
  (and (>= len 12)
       (let [b0 (bit-and 0xFF (long (aget buf 0)))]
         (and (>= b0 128) (<= b0 191)))))

(defn rtcp-packet?
  "True if RTP/RTCP packet has payload type in 192..223 (RTCP range)."
  [^bytes buf ^long len]
  (and (rtp-packet? buf len)
       (let [pt (bit-and 0xFF (long (aget buf 1)))]
         (and (>= pt 192) (<= pt 223)))))

(defn- build-rtp-packet
  ^bytes [pt marker? seq-num ts90 ssrc ^bytes payload]
  (let [pt      (long pt)
        seq-num (long seq-num)
        ts90    (long ts90)
        ssrc    (long ssrc)
        plen    (alength payload)
        out  (byte-array (+ 12 plen))]
    (aset-byte out 0 (unchecked-byte 0x80)) ;; V=2
    (aset-byte out 1 (unchecked-byte (bit-or (if marker? 0x80 0x00) (bit-and pt 0x7F))))
    (aset-byte out 2 (unchecked-byte (bit-and (unsigned-bit-shift-right seq-num 8) 0xFF)))
    (aset-byte out 3 (unchecked-byte (bit-and seq-num 0xFF)))
    (aset-byte out 4 (unchecked-byte (bit-and (unsigned-bit-shift-right ts90 24) 0xFF)))
    (aset-byte out 5 (unchecked-byte (bit-and (unsigned-bit-shift-right ts90 16) 0xFF)))
    (aset-byte out 6 (unchecked-byte (bit-and (unsigned-bit-shift-right ts90 8) 0xFF)))
    (aset-byte out 7 (unchecked-byte (bit-and ts90 0xFF)))
    (aset-byte out 8 (unchecked-byte (bit-and (unsigned-bit-shift-right ssrc 24) 0xFF)))
    (aset-byte out 9 (unchecked-byte (bit-and (unsigned-bit-shift-right ssrc 16) 0xFF)))
    (aset-byte out 10 (unchecked-byte (bit-and (unsigned-bit-shift-right ssrc 8) 0xFF)))
    (aset-byte out 11 (unchecked-byte (bit-and ssrc 0xFF)))
    (System/arraycopy payload 0 out 12 plen)
    out))

(defn- extract-avcc-nalus
  "Extract raw NALU byte[]s from an RTMP/FLV AVC NALU payload (starting at offset 5)."
  [^bytes flv-pay ^long nal-len-size]
  (let [n (alength flv-pay)]
    (loop [off 5 out []]
      (if (> (+ off nal-len-size) n)
        out
        (let [nlen (loop [i 0 acc 0]
                     (if (< i nal-len-size)
                       (recur (inc i)
                              (bit-or (bit-shift-left acc 8)
                                      (bit-and 0xFF (long (aget flv-pay (+ off i))))))
                       acc))
              start (+ off nal-len-size)
              end   (+ start nlen)]
          (if (and (pos? nlen) (<= end n))
            (recur (long end) (conj out (Arrays/copyOfRange flv-pay (int start) (int end))))
            out))))))

(defn packetize-avc-frame!
  "Convert one FLV/RTMP AVC video packet into a vector of RFC 6184 RTP byte[] packets.
   Prepends SPS & PPS on keyframes so WebRTC browsers decode immediately."
  [{:keys [pt ssrc seq-atom]} avc-cfg ^bytes flv-pay ts-ms keyframe?]
  (let [ts-ms     (long ts-ms)
        raw-nalus (extract-avcc-nalus flv-pay (long (or (:nal-len-size avc-cfg) 4)))
        nalus     (if (and keyframe? avc-cfg)
                    (vec (concat (:sps avc-cfg) (:pps avc-cfg) raw-nalus))
                    raw-nalus)
        ts90      (bit-and 0xFFFFFFFF (* ts-ms 90))
        cnt       (count nalus)
        next-seq! #(let [s (swap! seq-atom (fn [x] (bit-and 0xFFFF (inc (long x)))))]
                     (bit-and 0xFFFF (dec (long s))))]
    (loop [idx 0 out []]
      (if (>= idx cnt)
        out
        (let [^bytes nalu (nth nalus idx)
              nlen        (alength nalu)
              last-nalu?  (= idx (dec cnt))]
          (if (<= nlen max-rtp-payload)
            (recur (inc idx)
                   (conj out (build-rtp-packet pt last-nalu? (next-seq!) ts90 ssrc nalu)))
            ;; FU-A fragmentation (type 28)
            (let [hdr      (bit-and 0xFF (long (aget nalu 0)))
                  fnri     (bit-and hdr 0xE0)
                  ntype    (bit-and hdr 0x1F)
                  fu-ind   (unchecked-byte (bit-or fnri 28))
                  max-frag (- max-rtp-payload 2)
                  frags
                  (loop [off 1 first? true acc []]
                    (if (>= off nlen)
                      acc
                      (let [flen  (min max-frag (- nlen off))
                            last? (>= (+ off flen) nlen)
                            fu-h  (unchecked-byte (bit-or (if first? 0x80 0x00)
                                                          (if last? 0x40 0x00)
                                                          ntype))
                            pay   (byte-array (+ 2 flen))]
                        (aset-byte pay 0 fu-ind)
                        (aset-byte pay 1 fu-h)
                        (System/arraycopy nalu (int off) pay 2 (int flen))
                        (recur (+ off flen) false
                               (conj acc (build-rtp-packet pt (and last-nalu? last?) (next-seq!) ts90 ssrc pay))))))]
              (recur (inc idx) (into out frags)))))))))

;; ---------------------------------------------------------------------------
;; RFC 6184 H.264 Depacketizer (for WHIP Publish: Browser RTP -> Hub FLV/AVCC)
;; ---------------------------------------------------------------------------

(defn create-depacketizer []
  (atom {:frame-nalus []
         :fu-buf      (ByteArrayOutputStream.)
         :in-fu?      false
         :sps         nil
         :pps         nil
         :sent-seq?   false
         :base-ts90   nil}))

(defn- rtp-pay-offset ^long [^bytes rtp ^long len]
  (let [b0   (bit-and 0xFF (long (aget rtp 0)))
        cc   (bit-and b0 0x0F)
        ext? (not= 0 (bit-and b0 0x10))
        base (+ 12 (* 4 cc))]
    (if (and ext? (>= len (+ base 4)))
      (let [ew (bit-or (bit-shift-left (bit-and 0xFF (long (aget rtp (+ base 2)))) 8)
                       (bit-and 0xFF (long (aget rtp (+ base 3)))))]
        (+ base 4 (* 4 ew)))
      base)))

(defn depacketize-rtp!
  "Feed a decrypted plain RTP H.264 packet into `depack`.
   Returns a vector of FLV/RTMP video packets when a frame completes (M=1)."
  [depack ^bytes rtp]
  (let [len (alength rtp)]
    (if (< len 13)
      []
      (let [marker? (not= 0 (bit-and 0x80 (long (aget rtp 1))))
            ts90    (bit-or (bit-shift-left (bit-and 0xFF (long (aget rtp 4))) 24)
                            (bit-shift-left (bit-and 0xFF (long (aget rtp 5))) 16)
                            (bit-shift-left (bit-and 0xFF (long (aget rtp 6))) 8)
                            (bit-and 0xFF (long (aget rtp 7))))
            poff    (rtp-pay-offset rtp len)
            plen    (- len poff)]
        (if (<= plen 0)
          []
          (let [b0    (bit-and 0xFF (long (aget rtp poff)))
                ntype (bit-and b0 0x1F)]
            (cond
              ;; Single NALU (1..23)
              (and (>= ntype 1) (<= ntype 23))
              (swap! depack update :frame-nalus conj (Arrays/copyOfRange rtp (int poff) (int len)))

              ;; STAP-A (24)
              (= ntype 24)
              (loop [o (inc poff)]
                (when (<= (+ o 2) len)
                  (let [sz (bit-or (bit-shift-left (bit-and 0xFF (long (aget rtp o))) 8)
                                   (bit-and 0xFF (long (aget rtp (inc o)))))
                        s  (+ o 2)
                        e  (+ s sz)]
                    (when (and (pos? sz) (<= e len))
                      (swap! depack update :frame-nalus conj (Arrays/copyOfRange rtp (int s) (int e)))
                      (recur e)))))

              ;; FU-A (28)
              (and (= ntype 28) (>= plen 2))
              (let [fu-h  (bit-and 0xFF (long (aget rtp (inc poff))))
                    start? (not= 0 (bit-and fu-h 0x80))
                    end?   (not= 0 (bit-and fu-h 0x40))
                    ^ByteArrayOutputStream fb (:fu-buf @depack)]
                (when start?
                  (.reset fb)
                  (.write fb (int (bit-or (bit-and b0 0xE0) (bit-and fu-h 0x1F))))
                  (swap! depack assoc :in-fu? true))
                (when (:in-fu? @depack)
                  (.write fb rtp (int (+ poff 2)) (int (- plen 2)))
                  (when end?
                    (let [full (.toByteArray fb)]
                      (.reset fb)
                      (swap! depack (fn [st] (-> st (assoc :in-fu? false) (update :frame-nalus conj full)))))))))

            ;; Flush complete frame on RTP Marker bit
            (if-not marker?
              []
              (let [st     @depack
                    nalus  (:frame-nalus st)
                    _      (swap! depack assoc :frame-nalus [])
                    base   (or (:base-ts90 st) (do (swap! depack assoc :base-ts90 ts90) ts90))
                    rel-ms (max 0 (quot (bit-and 0xFFFFFFFF (- ts90 (long base))) 90))
                    bos    (ByteArrayOutputStream.)]
                ;; Cache SPS (type 7) and PPS (type 8) across RTP packets in case browser sends them separately
                (doseq [^bytes nalu nalus]
                  (when (pos? (alength nalu))
                    (let [nt (bit-and 0x1F (long (aget nalu 0)))]
                      (cond
                        (= nt 7) (swap! depack assoc :sps nalu)
                        (= nt 8) (swap! depack assoc :pps nalu)))))
                (let [cur-st @depack]
                  (when (and (:sps cur-st) (:pps cur-st) (not (:sent-seq? cur-st)))
                    (.write bos (byte-array [0 0 0 1]) 0 4)
                    (.write bos ^bytes (:sps cur-st) 0 (alength ^bytes (:sps cur-st)))
                    (.write bos (byte-array [0 0 0 1]) 0 4)
                    (.write bos ^bytes (:pps cur-st) 0 (alength ^bytes (:pps cur-st)))))
                (doseq [^bytes nalu nalus]
                  (.write bos (byte-array [0 0 0 1]) 0 4)
                  (.write bos nalu 0 (alength nalu)))
                (let [{:keys [seq-hdr frame]} (enc/annex-b->flv-avc (.toByteArray bos))
                      out (cond-> []
                            (and seq-hdr (not (:sent-seq? @depack)))
                            (conj {:message-type-id proto/msg-video :timestamp 0 :payload seq-hdr})
                            frame
                            (conj {:message-type-id proto/msg-video :timestamp rel-ms :payload frame}))]
                  (when (and seq-hdr (not (:sent-seq? @depack)))
                    (swap! depack assoc :sent-seq? true))
                  out)))))))))
