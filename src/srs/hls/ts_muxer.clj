(ns srs.hls.ts-muxer
  "Pure Clojure MPEG-TS muxer for HLS streaming.
   Converts RTMP H.264/AVC (AVCC) and AAC packets into 188-byte MPEG-TS packets
   with PAT, PMT, PES, PCR, Annex-B NALUs, and ADTS audio frames."
  (:import [java.io ByteArrayOutputStream]))

(set! *warn-on-reflection* true)

(def ^:const ts-packet-size 188)
(def ^:const pid-pat   0x0000)
(def ^:const pid-pmt   0x1000)
(def ^:const pid-video 0x0100)
(def ^:const pid-audio 0x0101)

(def ^:const stream-type-avc  0x1B)
(def ^:const stream-type-hevc 0x24)
(def ^:const stream-type-aac  0x0F)

(def ^:private ^"[B" annex-b-start-code
  (byte-array [(byte 0) (byte 0) (byte 0) (byte 1)]))

(def ^:private ^"[B" h264-aud
  (byte-array [(byte 0) (byte 0) (byte 0) (byte 1) (byte 9) (unchecked-byte 0xF0)]))

(def ^:private ^"[B" h265-aud
  (byte-array [(byte 0) (byte 0) (byte 0) (byte 1) (byte 0x46) (byte 0x01) (byte 0x50)]))

(defn mpeg-crc32
  "Compute MPEG-2 CRC32 (polynomial 0x04C11DB7, init 0xFFFFFFFF, no final XOR)."
  ^long [^bytes data ^long offset ^long len]
  (loop [i   0
         crc (long 0xFFFFFFFF)]
    (if (< i len)
      (let [b (bit-and (long (aget data (+ offset i))) 0xFF)
            c (loop [bit 0
                     v   (bit-xor crc (bit-shift-left b 24))]
                (if (< bit 8)
                  (if (zero? (bit-and v 0x80000000))
                    (recur (inc bit) (bit-and (bit-shift-left v 1) 0xFFFFFFFF))
                    (recur (inc bit) (bit-and (bit-xor (bit-shift-left v 1) 0x04C11DB7) 0xFFFFFFFF)))
                  v))]
        (recur (inc i) (long c)))
      crc)))

(defn- write-u32-be!
  [^bytes buf ^long off ^long v]
  (aset-byte buf off       (unchecked-byte (bit-and (unsigned-bit-shift-right v 24) 0xFF)))
  (aset-byte buf (+ off 1) (unchecked-byte (bit-and (unsigned-bit-shift-right v 16) 0xFF)))
  (aset-byte buf (+ off 2) (unchecked-byte (bit-and (unsigned-bit-shift-right v 8) 0xFF)))
  (aset-byte buf (+ off 3) (unchecked-byte (bit-and v 0xFF))))

(defn- fill-ff!
  [^bytes buf ^long start]
  (loop [i start]
    (when (< i ts-packet-size)
      (aset-byte buf i (unchecked-byte 0xFF))
      (recur (inc i)))))

(defn build-pat-packet
  "Build a 188-byte MPEG-TS PAT packet mapping Program 1 -> PMT PID 0x1000."
  ^bytes [^long cc]
  (let [pkt (byte-array ts-packet-size)]
    ;; TS Header
    (aset-byte pkt 0 (byte 0x47))
    (aset-byte pkt 1 (byte 0x40)) ;; PUSI=1, PID high=0
    (aset-byte pkt 2 (byte 0x00)) ;; PID low=0
    (aset-byte pkt 3 (unchecked-byte (bit-or 0x10 (bit-and cc 0x0F))))
    ;; Pointer field
    (aset-byte pkt 4 (byte 0x00))
    ;; PAT section (starts at offset 5, 12 bytes before CRC)
    (aset-byte pkt 5  (byte 0x00)) ;; table_id = 0
    (aset-byte pkt 6  (unchecked-byte 0xB0))
    (aset-byte pkt 7  (byte 0x0D)) ;; section_length = 13
    (aset-byte pkt 8  (byte 0x00))
    (aset-byte pkt 9  (byte 0x01)) ;; transport_stream_id = 1
    (aset-byte pkt 10 (unchecked-byte 0xC1))
    (aset-byte pkt 11 (byte 0x00)) ;; section_number
    (aset-byte pkt 12 (byte 0x00)) ;; last_section_number
    (aset-byte pkt 13 (byte 0x00))
    (aset-byte pkt 14 (byte 0x01)) ;; program_number = 1
    (aset-byte pkt 15 (unchecked-byte 0xF0)) ;; reserved(111) + PMT PID 0x1000
    (aset-byte pkt 16 (byte 0x00))
    (write-u32-be! pkt 17 (mpeg-crc32 pkt 5 12))
    (fill-ff! pkt 21)
    pkt))

(defn build-pmt-packet
  "Build a 188-byte MPEG-TS PMT packet declaring Video (AVC 0x1B or HEVC 0x24) on 0x0100 and AAC on 0x0101."
  ^bytes
  ([^long cc] (build-pmt-packet cc stream-type-avc))
  ([^long cc ^long video-stream-type]
   (let [pkt (byte-array ts-packet-size)]
     ;; TS Header (PID = 0x1000)
     (aset-byte pkt 0 (byte 0x47))
     (aset-byte pkt 1 (byte 0x50)) ;; PUSI=1, PID high=0x10
     (aset-byte pkt 2 (byte 0x00)) ;; PID low=0x00
     (aset-byte pkt 3 (unchecked-byte (bit-or 0x10 (bit-and cc 0x0F))))
     ;; Pointer field
     (aset-byte pkt 4 (byte 0x00))
     ;; PMT section (starts at offset 5, 22 bytes before CRC)
     (aset-byte pkt 5  (byte 0x02)) ;; table_id = 2
     (aset-byte pkt 6  (unchecked-byte 0xB0))
     (aset-byte pkt 7  (byte 0x17)) ;; section_length = 23
     (aset-byte pkt 8  (byte 0x00))
     (aset-byte pkt 9  (byte 0x01)) ;; program_number = 1
     (aset-byte pkt 10 (unchecked-byte 0xC1))
     (aset-byte pkt 11 (byte 0x00))
     (aset-byte pkt 12 (byte 0x00))
     ;; PCR PID = 0x0100
     (aset-byte pkt 13 (unchecked-byte 0xE1))
     (aset-byte pkt 14 (byte 0x00))
     ;; program_info_length = 0
     (aset-byte pkt 15 (unchecked-byte 0xF0))
     (aset-byte pkt 16 (byte 0x00))
     ;; Stream 1: Video (AVC 0x1B or HEVC 0x24) on PID 0x0100
     (aset-byte pkt 17 (unchecked-byte video-stream-type))
     (aset-byte pkt 18 (unchecked-byte 0xE1))
     (aset-byte pkt 19 (byte 0x00))
     (aset-byte pkt 20 (unchecked-byte 0xF0))
     (aset-byte pkt 21 (byte 0x00))
     ;; Stream 2: AAC ADTS (0x0F) on PID 0x0101
     (aset-byte pkt 22 (byte stream-type-aac))
     (aset-byte pkt 23 (unchecked-byte 0xE1))
     (aset-byte pkt 24 (byte 0x01))
     (aset-byte pkt 25 (unchecked-byte 0xF0))
     (aset-byte pkt 26 (byte 0x00))
     (write-u32-be! pkt 27 (mpeg-crc32 pkt 5 22))
     (fill-ff! pkt 31)
     pkt)))

;; --- AVC (H.264) AVCC -> Annex-B ---

(defn parse-avc-config
  "Parse AVCDecoderConfigurationRecord from RTMP video sequence header payload.
   Returns {:nal-len-size :sps [byte[] ...] :pps [byte[] ...]} or nil."
  [^bytes payload]
  (when (and payload (>= (alength payload) 11))
    (let [nal-len-size (inc (bit-and (long (aget payload 9)) 0x03))
          num-sps      (bit-and (long (aget payload 10)) 0x1F)
          plen         (alength payload)]
      (loop [idx 11
             rem-sps num-sps
             sps []]
        (if (and (pos? rem-sps) (<= (+ idx 2) plen))
          (let [slen (bit-or (bit-shift-left (bit-and (long (aget payload idx)) 0xFF) 8)
                             (bit-and (long (aget payload (inc idx))) 0xFF))
                start (+ idx 2)]
            (if (<= (+ start slen) plen)
              (let [buf (byte-array slen)]
                (System/arraycopy payload start buf 0 slen)
                (recur (+ start slen) (dec rem-sps) (conj sps buf)))
              nil))
          (when (< idx plen)
            (let [num-pps (bit-and (long (aget payload idx)) 0xFF)]
              (loop [pidx (inc idx)
                     rem-pps num-pps
                     pps []]
                (if (and (pos? rem-pps) (<= (+ pidx 2) plen))
                  (let [len (bit-or (bit-shift-left (bit-and (long (aget payload pidx)) 0xFF) 8)
                                    (bit-and (long (aget payload (inc pidx))) 0xFF))
                        start (+ pidx 2)]
                    (if (<= (+ start len) plen)
                      (let [buf (byte-array len)]
                        (System/arraycopy payload start buf 0 len)
                        (recur (+ start len) (dec rem-pps) (conj pps buf)))
                      nil))
                  {:nal-len-size nal-len-size
                   :sps          sps
                   :pps          pps})))))))))

(defn avc-rtmp->annex-b
  "Convert an RTMP AVC NALU video payload into Annex-B elementary stream bytes.
   Prepends AUD, and on keyframes prepends SPS/PPS from avc-cfg."
  ^bytes [^bytes payload avc-cfg keyframe?]
  (when (and payload (>= (alength payload) 5))
    (let [nal-len-size (long (or (:nal-len-size avc-cfg) 4))
          plen         (alength payload)
          baos         (ByteArrayOutputStream. (+ plen 64))]
      (.write baos h264-aud)
      (when (and keyframe? avc-cfg)
        (doseq [s (:sps avc-cfg)]
          (let [^bytes sb s]
            (.write baos annex-b-start-code)
            (.write baos sb)))
        (doseq [p (:pps avc-cfg)]
          (let [^bytes pb p]
            (.write baos annex-b-start-code)
            (.write baos pb))))
      (loop [idx 5]
        (when (<= (+ idx nal-len-size) plen)
          (let [nlen (loop [k 0 acc 0]
                       (if (< k nal-len-size)
                         (recur (inc k)
                                (bit-or (bit-shift-left acc 8)
                                        (bit-and (long (aget payload (+ idx k))) 0xFF)))
                         acc))
                start (+ idx nal-len-size)]
            (when (and (pos? nlen) (<= (+ start nlen) plen))
              (.write baos annex-b-start-code)
              (.write baos payload (int start) (int nlen))
              (recur (long (+ start nlen)))))))
      (.toByteArray baos))))

(defn read-avc-cts
  "Read signed 24-bit composition time offset (ms) from RTMP AVC video payload bytes 2..4."
  ^long [^bytes payload]
  (if (and payload (>= (alength payload) 5))
    (let [raw (bit-or (bit-shift-left (bit-and (long (aget payload 2)) 0xFF) 16)
                      (bit-shift-left (bit-and (long (aget payload 3)) 0xFF) 8)
                      (bit-and (long (aget payload 4)) 0xFF))]
      (if (zero? (bit-and raw 0x800000))
        raw
        (- raw 0x1000000)))
    0))

;; --- HEVC (H.265) HVCC -> Annex-B (E-RTMP & Legacy) ---

(defn parse-hevc-config
  "Parse HEVCDecoderConfigurationRecord starting at byte 5 of an E-RTMP or legacy HEVC sequence header.
   Returns {:nal-len-size :param-sets [byte[] ...]} containing VPS/SPS/PPS NALUs, or nil."
  [^bytes payload]
  (when (and payload (>= (alength payload) 28))
    (let [nal-len-size (inc (bit-and (long (aget payload 26)) 0x03))
          num-arrays   (bit-and (long (aget payload 27)) 0xFF)
          plen         (alength payload)]
      (loop [idx   28
             rem-a num-arrays
             psets []]
        (if (and (pos? rem-a) (<= (+ idx 3) plen))
          (let [nal-type  (bit-and (long (aget payload idx)) 0x3F)
                num-nalus (bit-or (bit-shift-left (bit-and (long (aget payload (+ idx 1))) 0xFF) 8)
                                  (bit-and (long (aget payload (+ idx 2))) 0xFF))
                keep?     (or (= nal-type 32) (= nal-type 33) (= nal-type 34))]
            (let [[next-idx next-psets]
                  (loop [nidx (+ idx 3)
                         rem-n num-nalus
                         acc   psets]
                    (if (and (pos? rem-n) (<= (+ nidx 2) plen))
                      (let [nlen  (bit-or (bit-shift-left (bit-and (long (aget payload nidx)) 0xFF) 8)
                                          (bit-and (long (aget payload (+ nidx 1))) 0xFF))
                            start (+ nidx 2)]
                        (if (<= (+ start nlen) plen)
                          (let [next-acc (if keep?
                                           (let [buf (byte-array nlen)]
                                             (System/arraycopy payload start buf 0 nlen)
                                             (conj acc buf))
                                           acc)]
                            (recur (+ start nlen) (dec rem-n) next-acc))
                          [plen acc]))
                      [nidx acc]))]
              (recur (long next-idx) (dec rem-a) next-psets)))
          {:nal-len-size nal-len-size
           :param-sets   psets})))))

(defn read-hevc-cts
  "Read signed 24-bit composition time offset (ms) from an E-RTMP or legacy HEVC video payload."
  ^long [^bytes payload]
  (if (and payload (>= (alength payload) 5))
    (let [b0  (bit-and (long (aget payload 0)) 0xFF)
          ex? (not= 0 (bit-and b0 0x80))]
      (if ex?
        (let [pkt-type (bit-and b0 0x0F)]
          (if (and (= pkt-type 1) (>= (alength payload) 8))
            (let [raw (bit-or (bit-shift-left (bit-and (long (aget payload 5)) 0xFF) 16)
                              (bit-shift-left (bit-and (long (aget payload 6)) 0xFF) 8)
                              (bit-and (long (aget payload 7)) 0xFF))]
              (if (zero? (bit-and raw 0x800000)) raw (- raw 0x1000000)))
            0))
        (read-avc-cts payload)))
    0))

(defn hevc-rtmp->annex-b
  "Convert an E-RTMP (PacketType 1 or 3) or legacy HEVC video payload into Annex-B elementary stream bytes.
   Prepends HEVC AUD, and on keyframes prepends VPS/SPS/PPS from hevc-cfg."
  ^bytes [^bytes payload hevc-cfg keyframe?]
  (when (and payload (>= (alength payload) 5))
    (let [b0           (bit-and (long (aget payload 0)) 0xFF)
          ex?          (not= 0 (bit-and b0 0x80))
          pkt-type     (bit-and b0 0x0F)
          start-offset (long (cond
                               (not ex?)        5
                               (= pkt-type 1)   8 ;; 1 hdr + 4 FourCC + 3 CTS
                               (= pkt-type 3)   5 ;; 1 hdr + 4 FourCC (CodedFramesX, no CTS)
                               :else            -1))]
      (when (and (>= start-offset 0) (< start-offset (alength payload)))
        (let [nal-len-size (long (or (:nal-len-size hevc-cfg) 4))
              plen         (alength payload)
              baos         (ByteArrayOutputStream. (+ plen 96))]
          (.write baos h265-aud)
          (when (and keyframe? hevc-cfg)
            (doseq [ps (:param-sets hevc-cfg)]
              (let [^bytes pb ps]
                (.write baos annex-b-start-code)
                (.write baos pb))))
          (loop [idx start-offset]
            (when (<= (+ idx nal-len-size) plen)
              (let [nlen (loop [k 0 acc 0]
                           (if (< k nal-len-size)
                             (recur (inc k)
                                    (bit-or (bit-shift-left acc 8)
                                            (bit-and (long (aget payload (+ idx k))) 0xFF)))
                             acc))
                    start (+ idx nal-len-size)]
                (when (and (pos? nlen) (<= (+ start nlen) plen))
                  (.write baos annex-b-start-code)
                  (.write baos payload (int start) (int nlen))
                  (recur (long (+ start nlen)))))))
          (.toByteArray baos))))))

;; --- AAC AudioSpecificConfig -> ADTS ---

(defn parse-aac-config
  "Parse 2-byte AudioSpecificConfig from RTMP AAC sequence header payload (bytes 2..3)."
  [^bytes payload]
  (when (and payload (>= (alength payload) 4))
    (let [b0 (bit-and (long (aget payload 2)) 0xFF)
          b1 (bit-and (long (aget payload 3)) 0xFF)
          obj-type   (unsigned-bit-shift-right b0 3)
          sr-idx     (bit-or (bit-shift-left (bit-and b0 0x07) 1)
                             (unsigned-bit-shift-right b1 7))
          chan-cfg   (bit-and (unsigned-bit-shift-right b1 3) 0x0F)]
      {:profile         (max 0 (dec obj-type))
       :sample-rate-idx sr-idx
       :channel-cfg     chan-cfg})))

(defn aac-rtmp->adts
  "Wrap RTMP raw AAC audio payload (starting at byte 2) with a 7-byte ADTS header."
  ^bytes [^bytes payload {:keys [profile sample-rate-idx channel-cfg]}]
  (when (and payload (> (alength payload) 2) (some? profile))
    (let [raw-len   (- (alength payload) 2)
          frame-len (+ 7 raw-len)
          p         (long profile)
          sr        (long sample-rate-idx)
          ch        (long channel-cfg)
          out       (byte-array frame-len)]
      (aset-byte out 0 (unchecked-byte 0xFF))
      (aset-byte out 1 (unchecked-byte 0xF1)) ;; MPEG-4, Layer 0, no CRC
      (aset-byte out 2 (unchecked-byte (bit-or (bit-shift-left (bit-and p 0x03) 6)
                                               (bit-shift-left (bit-and sr 0x0F) 2)
                                               (unsigned-bit-shift-right (bit-and ch 0x04) 2))))
      (aset-byte out 3 (unchecked-byte (bit-or (bit-shift-left (bit-and ch 0x03) 6)
                                               (unsigned-bit-shift-right (bit-and frame-len 0x1800) 11))))
      (aset-byte out 4 (unchecked-byte (bit-and (unsigned-bit-shift-right frame-len 3) 0xFF)))
      (aset-byte out 5 (unchecked-byte (bit-or (bit-shift-left (bit-and frame-len 0x07) 5) 0x1F)))
      (aset-byte out 6 (unchecked-byte 0xFC))
      (System/arraycopy payload 2 out 7 raw-len)
      out)))

;; --- PES & TS Packetization ---

(defn- write-pes-ts!
  [^bytes buf ^long off ^long marker ^long ts90]
  (let [t (bit-and ts90 0x1FFFFFFFF)]
    (aset-byte buf off       (unchecked-byte (bit-or marker (bit-and (unsigned-bit-shift-right t 29) 0x0E) 0x01)))
    (aset-byte buf (+ off 1) (unchecked-byte (bit-and (unsigned-bit-shift-right t 22) 0xFF)))
    (aset-byte buf (+ off 2) (unchecked-byte (bit-or (bit-and (unsigned-bit-shift-right t 14) 0xFE) 0x01)))
    (aset-byte buf (+ off 3) (unchecked-byte (bit-and (unsigned-bit-shift-right t 7) 0xFF)))
    (aset-byte buf (+ off 4) (unchecked-byte (bit-or (bit-and (bit-shift-left t 1) 0xFE) 0x01)))))

(defn build-pes
  "Wrap elementary stream bytes in a PES packet (video: stream-id 0xE0, audio: 0xC0)."
  ^bytes [stream-id ^bytes es-data pts90 dts90 video?]
  (let [sid      (long stream-id)
        pts      (long pts90)
        dts      (long dts90)
        has-dts? (and video? (not= pts dts))
        hdr-ext  (if has-dts? 10 5)
        pes-hdr  (+ 9 hdr-ext)
        es-len   (alength es-data)
        pes-len  (if video? 0 (+ 3 hdr-ext es-len))
        out      (byte-array (+ pes-hdr es-len))]
    ;; Packet start code prefix 0x000001
    (aset-byte out 0 (byte 0x00))
    (aset-byte out 1 (byte 0x00))
    (aset-byte out 2 (byte 0x01))
    (aset-byte out 3 (unchecked-byte sid))
    (aset-byte out 4 (unchecked-byte (bit-and (unsigned-bit-shift-right pes-len 8) 0xFF)))
    (aset-byte out 5 (unchecked-byte (bit-and pes-len 0xFF)))
    (aset-byte out 6 (unchecked-byte 0x80)) ;; marker bits '10'
    (aset-byte out 7 (unchecked-byte (if has-dts? 0xC0 0x80))) ;; PTS_DTS_flags
    (aset-byte out 8 (unchecked-byte hdr-ext))
    (if has-dts?
      (do
        (write-pes-ts! out 9 0x30 pts)
        (write-pes-ts! out 14 0x10 dts))
      (write-pes-ts! out 9 0x20 pts))
    (System/arraycopy es-data 0 out pes-hdr es-len)
    out))

(defn- write-pcr!
  [^bytes buf ^long off ^long pcr-base]
  (let [b (bit-and pcr-base 0x1FFFFFFFF)]
    (aset-byte buf off       (unchecked-byte (bit-and (unsigned-bit-shift-right b 25) 0xFF)))
    (aset-byte buf (+ off 1) (unchecked-byte (bit-and (unsigned-bit-shift-right b 17) 0xFF)))
    (aset-byte buf (+ off 2) (unchecked-byte (bit-and (unsigned-bit-shift-right b 9) 0xFF)))
    (aset-byte buf (+ off 3) (unchecked-byte (bit-and (unsigned-bit-shift-right b 1) 0xFF)))
    (aset-byte buf (+ off 4) (unchecked-byte (bit-or (bit-shift-left (bit-and b 0x01) 7) 0x7E)))
    (aset-byte buf (+ off 5) (byte 0x00))))

(defn packetize-pes!
  "Split a PES byte array into 188-byte TS packets and write them into ByteArrayOutputStream.
   Returns the next continuity counter (0..15)."
  [^ByteArrayOutputStream out pid start-cc ^bytes pes with-pcr? pcr-base]
  (let [total (alength pes)
        pid-l (long pid)
        pcr-l (long pcr-base)]
    (loop [off    0
           first? true
           cc     (bit-and (long start-cc) 0x0F)]
      (if (>= off total)
        cc
        (let [pkt        (byte-array ts-packet-size)
              rem-bytes  (- total off)
              pcr-now?   (and first? with-pcr?)
              min-af     (if pcr-now? 8 0) ;; 1 len + 1 flags + 6 PCR
              max-pay    (- 184 min-af)
              pay-len    (min rem-bytes max-pay)
              stuff      (- max-pay pay-len)
              has-af?    (or pcr-now? (pos? stuff))
              afc        (if has-af? 0x30 0x10)]
          ;; 4-byte TS Header
          (aset-byte pkt 0 (byte 0x47))
          (aset-byte pkt 1 (unchecked-byte (bit-or (if first? 0x40 0x00)
                                                   (bit-and (unsigned-bit-shift-right pid-l 8) 0x1F))))
          (aset-byte pkt 2 (unchecked-byte (bit-and pid-l 0xFF)))
          (aset-byte pkt 3 (unchecked-byte (bit-or afc cc)))
          (let [pay-off
                (if has-af?
                  (let [af-total (+ min-af stuff)
                        af-len   (dec af-total)]
                    (aset-byte pkt 4 (unchecked-byte af-len))
                    (when (pos? af-len)
                      (if pcr-now?
                        (do
                          (aset-byte pkt 5 (byte 0x50)) ;; random_access=1, PCR_flag=1
                          (write-pcr! pkt 6 pcr-l)
                          (loop [s 12]
                            (when (< s (+ 4 af-total))
                              (aset-byte pkt s (unchecked-byte 0xFF))
                              (recur (inc s)))))
                        (do
                          (aset-byte pkt 5 (byte 0x00))
                          (loop [s 6]
                            (when (< s (+ 4 af-total))
                              (aset-byte pkt s (unchecked-byte 0xFF))
                              (recur (inc s)))))))
                    (+ 4 af-total))
                  4)]
            (System/arraycopy pes off pkt pay-off pay-len)
            (.write out pkt 0 ts-packet-size)
            (recur (+ off pay-len) false (bit-and (inc cc) 0x0F))))))))
