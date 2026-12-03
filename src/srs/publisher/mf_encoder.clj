(ns srs.publisher.mf-encoder
  "Pure Clojure Windows Media Foundation H.264 Video Encoder (CLSID_CMSH264EncoderMFT)
   via Java 21 FFM + Annex-B to FLV/RTMP AVCC packetizer — zero FFmpeg dependency!"
  (:require [srs.player.mf-decoder :as mf]
            [srs.player.win32 :as w])
  (:import [java.io ByteArrayOutputStream]
           [java.lang.foreign Arena FunctionDescriptor MemoryLayout MemorySegment]
           [java.lang.invoke MethodHandle]))

(set! *warn-on-reflection* true)

(def ^:const clsctx-inproc-server           1)
(def ^:const mft-msg-begin-streaming        0x10000000)
(def ^:const mft-msg-start-of-stream        0x10000003)
(def ^:const mf-e-transform-need-more-input (unchecked-int 0xC00D6D72))

(defn- alloc-enc-guids
  [^Arena arena]
  {:clsid-h264-enc  (w/alloc-guid arena 0x6ca50344 0x051a 0x4ded [0x97 0x79 0xa4 0x33 0x05 0x16 0x5e 0x35])
   :iid-codec-api   (w/alloc-guid arena 0x901db4c7 0x31ce 0x41a2 [0x85 0xdc 0x8f 0xa0 0xbf 0x41 0xb8 0xda])
   :api-mean-br     (w/alloc-guid arena 0xf7222374 0x2144 0x4815 [0xb5 0x50 0xa3 0x7f 0x8e 0x12 0xee 0x52])
   :api-force-kf    (w/alloc-guid arena 0x398c1b98 0x8353 0x475a [0x9e 0xf2 0x8f 0x26 0x5d 0x26 0x03 0x45])
   :api-gop-size    (w/alloc-guid arena 0x9561c3e8 0xea9e 0x4435 [0x9b 0x1e 0xa9 0x3e 0x69 0x18 0x94 0xd8])
   :mt-avg-bitrate  (w/alloc-guid arena 0x20332624 0xfb0d 0x4d9e [0xbd 0x0d 0xcb 0xf6 0x78 0x6c 0x10 0x2e])
   :mt-frame-rate   (w/alloc-guid arena 0xc459a2e8 0x3d2c 0x4e44 [0xb1 0x32 0xfe 0xe5 0x15 0x6c 0x7b 0xb0])
   :mt-interlace    (w/alloc-guid arena 0xe2724bb8 0xe676 0x4806 [0xb4 0xb2 0xa8 0xd6 0xef 0xb4 0x4c 0xcd])
   :mt-profile      (w/alloc-guid arena 0xad76a80b 0x2d5c 0x4e0b [0xb3 0x75 0x64 0xe5 0x20 0x13 0x70 0x36])})

(defn- attr-set-guid! [^MemorySegment mt ^MemorySegment k ^MemorySegment v]
  (let [^MethodHandle f (w/vtable-fn mt 24 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k v]))) "SetGUID")))

(defn- attr-set-u32! [^MemorySegment mt ^MemorySegment k ^long v]
  (let [^MethodHandle f (w/vtable-fn mt 21 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_INT])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k (int v)]))) "SetUINT32")))

(defn- attr-set-u64! [^MemorySegment mt ^MemorySegment k ^long v]
  (let [^MethodHandle f (w/vtable-fn mt 22 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_LONG])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k v]))) "SetUINT64")))

;; --- Pure Clojure Annex-B -> FLV/RTMP AVCC Conversion ---

(defn split-annex-b-nalus
  "Split an Annex-B H.264 byte[] stream into a vector of raw NALU byte[]s (without start codes)."
  [^bytes data]
  (let [n (alength data)]
    (loop [i 0 starts []]
      (if (>= i (- n 3))
        (if (empty? starts)
          []
          (let [cnt (count starts)]
            (vec (for [k (range cnt)
                       :let [[s-off sc-len] (nth starts k)
                             nalu-start (+ (long s-off) (long sc-len))
                             nalu-end   (if (< (inc k) cnt)
                                          (long (first (nth starts (inc k))))
                                          n)
                             len        (- nalu-end nalu-start)]
                       :when (pos? len)]
                   (let [buf (byte-array len)]
                     (System/arraycopy data (int nalu-start) buf 0 (int len))
                     buf)))))
        (let [b0 (aget data i)
              b1 (aget data (+ i 1))
              b2 (aget data (+ i 2))]
          (cond
            (and (zero? b0) (zero? b1) (= 1 b2))
            (recur (+ i 3) (conj starts [i 3]))

            (and (< (+ i 3) n) (zero? b0) (zero? b1) (zero? b2) (= 1 (aget data (+ i 3))))
            (recur (+ i 4) (conj starts [i 4]))

            :else
            (recur (inc i) starts)))))))

(defn build-avc-seq-header
  "Build a FLV/RTMP AVC Sequence Header payload (0x17 0x00 ...) from SPS and PPS NALU byte[]s."
  ^bytes [^bytes sps ^bytes pps]
  (let [baos (ByteArrayOutputStream. (+ 16 (alength sps) (alength pps)))
        slen (alength sps)
        plen (alength pps)]
    ;; FLV Video Tag Header: KeyFrame(1) | AVC(7), AVCPacketType=0 (SeqHdr), CTS=0
    (.write baos 0x17)
    (.write baos 0x00)
    (.write baos 0x00)
    (.write baos 0x00)
    (.write baos 0x00)
    ;; AVCDecoderConfigurationRecord
    (.write baos 0x01)                                ;; configurationVersion
    (.write baos (bit-and (int (aget sps 1)) 0xFF))   ;; AVCProfileIndication
    (.write baos (bit-and (int (aget sps 2)) 0xFF))   ;; profile_compatibility
    (.write baos (bit-and (int (aget sps 3)) 0xFF))   ;; AVCLevelIndication
    (.write baos 0xFF)                                ;; lengthSizeMinusOne = 3 (4-byte NALU lengths)
    (.write baos 0xE1)                                ;; numOfSPS = 1
    (.write baos (bit-and (unsigned-bit-shift-right slen 8) 0xFF))
    (.write baos (bit-and slen 0xFF))
    (.write baos sps 0 slen)
    (.write baos 0x01)                                ;; numOfPPS = 1
    (.write baos (bit-and (unsigned-bit-shift-right plen 8) 0xFF))
    (.write baos (bit-and plen 0xFF))
    (.write baos pps 0 plen)
    (.toByteArray baos)))

(defn annex-b->flv-avc
  "Convert an Annex-B encoded H.264 access unit into {:seq-hdr byte[]|nil :frame byte[]|nil :keyframe? bool}."
  [^bytes annex-b]
  (let [nalus   (split-annex-b-nalus annex-b)
        sps     (some #(when (= 7 (bit-and (int (aget ^bytes % 0)) 0x1F)) %) nalus)
        pps     (some #(when (= 8 (bit-and (int (aget ^bytes % 0)) 0x1F)) %) nalus)
        seq-hdr (when (and sps pps) (build-avc-seq-header sps pps))
        slices  (filterv #(let [t (bit-and (int (aget ^bytes % 0)) 0x1F)]
                            (and (not= t 7) (not= t 8) (not= t 9)))
                         nalus)
        kf?     (boolean (some #(= 5 (bit-and (int (aget ^bytes % 0)) 0x1F)) slices))]
    {:seq-hdr   seq-hdr
     :keyframe? kf?
     :frame     (when (seq slices)
                  (let [baos (ByteArrayOutputStream. (+ 16 (alength annex-b)))]
                    (.write baos (if kf? 0x17 0x27))
                    (.write baos 0x01) ;; NALU
                    (.write baos 0x00)
                    (.write baos 0x00)
                    (.write baos 0x00)
                    (doseq [n slices]
                      (let [^bytes nb n
                            nlen (alength nb)]
                        (.write baos (bit-and (unsigned-bit-shift-right nlen 24) 0xFF))
                        (.write baos (bit-and (unsigned-bit-shift-right nlen 16) 0xFF))
                        (.write baos (bit-and (unsigned-bit-shift-right nlen 8) 0xFF))
                        (.write baos (bit-and nlen 0xFF))
                        (.write baos nb 0 nlen)))
                    (.toByteArray baos)))}))

;; --- Media Foundation H.264 Encoder MFT ---

(defn create-h264-encoder!
  "Create a Microsoft H.264 Media Foundation MFT encoder (NV12 -> Annex-B H.264 Baseline)."
  [{:keys [^Arena arena guids ^MethodHandle co-create ^MethodHandle create-mt] :as mf-ctx}
   width height fps bitrate]
  (let [w-l   (long width)
        h-l   (long height)
        fps-l (long fps)
        br-l  (long bitrate)
        eg    (alloc-enc-guids arena)
        pp-mft (.allocate arena w/C_PTR)
        _     (w/check-hr! (int (.invokeWithArguments co-create
                                                      (object-array [(:clsid-h264-enc eg) MemorySegment/NULL
                                                                     (int clsctx-inproc-server) (:iid-mft guids) pp-mft])))
                           "CoCreateInstance(CMSH264EncoderMFT)")
        mft   (.get pp-mft w/C_PTR 0)
        ^MethodHandle f-set-in  (w/vtable-fn mft 15 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
        ^MethodHandle f-set-out (w/vtable-fn mft 16 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
        ^MethodHandle f-msg     (w/vtable-fn mft 23 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_LONG])))
        ^MethodHandle f-os-info (w/vtable-fn mft 7  (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR])))
        fsz   (bit-or (bit-shift-left w-l 32) h-l)
        fr    (bit-or (bit-shift-left fps-l 32) 1)]
    ;; 1. Output Type MUST be set first on CMSH264EncoderMFT
    (let [pp-out (.allocate arena w/C_PTR)
          _      (w/check-hr! (int (.invokeWithArguments create-mt (object-array [pp-out]))) "MFCreateMediaType(H264Out)")
          out-mt (.get pp-out w/C_PTR 0)]
      (attr-set-guid! out-mt (:mt-major guids) (:major-video guids))
      (attr-set-guid! out-mt (:mt-subtype guids) (:sub-h264 guids))
      (attr-set-u32!  out-mt (:mt-avg-bitrate eg) br-l)
      (attr-set-u32!  out-mt (:mt-interlace eg) 2)   ;; Progressive
      (attr-set-u64!  out-mt (:mt-frame-sz guids) fsz)
      (attr-set-u64!  out-mt (:mt-frame-rate eg) fr)
      (attr-set-u32!  out-mt (:mt-profile eg) 66)    ;; Baseline profile (low latency, no B-frames)
      (w/check-hr! (int (.invokeWithArguments f-set-out (object-array [mft (int 0) out-mt (int 0)]))) "H264Enc::SetOutputType")
      (w/com-release! out-mt))

    ;; 2. Input Type (NV12)
    (let [pp-in (.allocate arena w/C_PTR)
          _     (w/check-hr! (int (.invokeWithArguments create-mt (object-array [pp-in]))) "MFCreateMediaType(NV12In)")
          in-mt (.get pp-in w/C_PTR 0)]
      (attr-set-guid! in-mt (:mt-major guids) (:major-video guids))
      (attr-set-guid! in-mt (:mt-subtype guids) (:sub-nv12 guids))
      (attr-set-u32!  in-mt (:mt-interlace eg) 2)
      (attr-set-u64!  in-mt (:mt-frame-sz guids) fsz)
      (attr-set-u64!  in-mt (:mt-frame-rate eg) fr)
      (w/check-hr! (int (.invokeWithArguments f-set-in (object-array [mft (int 0) in-mt (int 0)]))) "H264Enc::SetInputType")
      (w/com-release! in-mt))

    ;; 3. Start streaming, query ICodecAPI for live DBR bitrate updates, & read output stream info
    (.invokeWithArguments f-msg (object-array [mft (int mft-msg-begin-streaming) (long 0)]))
    (.invokeWithArguments f-msg (object-array [mft (int mft-msg-start-of-stream) (long 0)]))
    (let [os-info (.allocate arena 16 4)
          _       (w/check-hr! (int (.invokeWithArguments f-os-info (object-array [mft (int 0) os-info]))) "H264Enc::GetOutputStreamInfo")
          pp-capi (.allocate arena w/C_PTR)
          ^MethodHandle f-qi (w/vtable-fn mft 0 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
          capi-hr (int (.invokeWithArguments f-qi (object-array [mft (:iid-codec-api eg) pp-capi])))
          capi    (when (zero? capi-hr) (.get pp-capi w/C_PTR 0))
          f-sv    (when capi (w/vtable-fn capi 9 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR]))))
          enc-map {:mf           mf-ctx
                   :mft          mft
                   :codec-api    capi
                   :api-mean-br  (:api-mean-br eg)
                   :api-force-kf (:api-force-kf eg)
                   :api-gop-size (:api-gop-size eg)
                   :f-set-val    f-sv
                   :fps          fps-l
                   :flags        (.get os-info w/C_INT 0)
                   :cb-size      (max 262144 (.get os-info w/C_INT 4))
                   :f-in         (w/vtable-fn mft 24 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
                   :f-out        (w/vtable-fn mft 25 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT w/C_PTR w/C_PTR])))}]
      ;; Configure 1-second GOP size for fast recovery & low-latency Whole-GOP dropping
      (when (and capi f-sv)
        (with-open [tmp (Arena/ofConfined)]
          (let [v (.allocate tmp 24 8)]
            (.set v w/C_SHORT 0 (short 19)) ;; VT_UI4
            (.set v w/C_INT 8 (int fps-l))
            (.invokeWithArguments ^MethodHandle f-sv (object-array [capi (:api-gop-size eg) v])))))
      enc-map)))

(defn- codec-set-ui4!
  [{:keys [codec-api ^MethodHandle f-set-val]} ^MemorySegment api-guid val-u32]
  (if (and codec-api f-set-val)
    (with-open [tmp (Arena/ofConfined)]
      ;; VARIANT (24 bytes on x64): vt = 19 (VT_UI4), ulVal at offset 8
      (let [variant (.allocate tmp 24 8)]
        (.set variant w/C_SHORT 0 (short 19))
        (.set variant w/C_INT 8 (int (long val-u32)))
        (zero? (int (.invokeWithArguments f-set-val (object-array [codec-api api-guid variant]))))))
    false))

(defn set-bitrate!
  "Dynamically update the running H.264 encoder mean bitrate (bps) via ICodecAPI::SetValue without restarting."
  [encoder new-bps]
  (codec-set-ui4! encoder (:api-mean-br encoder) new-bps))

(defn force-keyframe!
  "Request an immediate IDR keyframe from the running H.264 encoder (used after Whole-GOP drop)."
  [encoder]
  (codec-set-ui4! encoder (:api-force-kf encoder) 1))

(defn- make-enc-sample!
  [{:keys [^MethodHandle create-sample ^MethodHandle create-buf]} ^Arena tmp-arena ^bytes data ts-ms dur-ms]
  (let [pp-s   (.allocate tmp-arena w/C_PTR)
        pp-b   (.allocate tmp-arena w/C_PTR)
        n      (alength data)
        _      (w/check-hr! (int (.invokeWithArguments create-sample (object-array [pp-s]))) "MFCreateSample")
        sample (.get pp-s w/C_PTR 0)
        _      (w/check-hr! (int (.invokeWithArguments create-buf (object-array [(int n) pp-b]))) "MFCreateMemoryBuffer")
        buf    (.get pp-b w/C_PTR 0)
        pp-ptr (.allocate tmp-arena w/C_PTR)
        ^MethodHandle f-lock    (w/vtable-fn buf 3 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        ^MethodHandle f-unlock  (w/vtable-fn buf 4 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        ^MethodHandle f-setlen  (w/vtable-fn buf 6 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT])))
        ^MethodHandle f-addbuf  (w/vtable-fn sample 42 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-settime (w/vtable-fn sample 36 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG])))
        ^MethodHandle f-setdur  (w/vtable-fn sample 38 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG])))]
    (w/check-hr! (int (.invokeWithArguments f-lock (object-array [buf pp-ptr MemorySegment/NULL MemorySegment/NULL]))) "EncInBuf::Lock")
    (let [dst (.reinterpret (.get pp-ptr w/C_PTR 0) n)]
      (MemorySegment/copy data 0 dst w/C_BYTE 0 n))
    (w/check-hr! (int (.invokeWithArguments f-unlock (object-array [buf]))) "EncInBuf::Unlock")
    (w/check-hr! (int (.invokeWithArguments f-setlen (object-array [buf (int n)]))) "EncInBuf::SetCurrentLength")
    (w/check-hr! (int (.invokeWithArguments f-addbuf (object-array [sample buf]))) "EncInSample::AddBuffer")
    (.invokeWithArguments f-settime (object-array [sample (* (long ts-ms) 10000)]))
    (.invokeWithArguments f-setdur  (object-array [sample (* (long dur-ms) 10000)]))
    (w/com-release! buf)
    sample))

(defn encode-nv12-frame!
  "Feed one NV12 byte[] frame to CMSH264EncoderMFT and return a vector of encoded Annex-B byte[] access units."
  [{:keys [mf mft fps flags cb-size ^MethodHandle f-in ^MethodHandle f-out]} ^bytes nv12 ts-ms]
  (with-open [tmp (Arena/ofConfined)]
    (let [dur-ms    (quot 1000 (max 1 (long fps)))
          in-sample (make-enc-sample! mf tmp nv12 ts-ms dur-ms)]
      (try
        (.invokeWithArguments f-in (object-array [mft (int 0) in-sample (int 0)]))
        (finally
          (w/com-release! in-sample)))
      (let [out-buf   (.allocate tmp 32 8)
            p-status  (.allocate tmp w/C_INT)
            provides? (not= 0 (bit-and (long flags) 0x300))
            {:keys [^MethodHandle create-sample ^MethodHandle create-buf]} mf]
        (loop [packets []]
          (let [^MemorySegment out-sample
                (if provides?
                  MemorySegment/NULL
                  (let [pp-s (.allocate tmp w/C_PTR)
                        pp-b (.allocate tmp w/C_PTR)
                        _    (w/check-hr! (int (.invokeWithArguments create-sample (object-array [pp-s]))) "MFCreateSample(encOut)")
                        s    (.get pp-s w/C_PTR 0)
                        _    (w/check-hr! (int (.invokeWithArguments create-buf (object-array [(int cb-size) pp-b]))) "MFCreateMemoryBuffer(encOut)")
                        b    (.get pp-b w/C_PTR 0)
                        ^MethodHandle f-add (w/vtable-fn s 42 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))]
                    (.invokeWithArguments f-add (object-array [s b]))
                    (w/com-release! b)
                    s))]
            (.set out-buf w/C_INT 0 (int 0))
            (.set out-buf w/C_PTR 8 out-sample)
            (.set out-buf w/C_INT 16 (int 0))
            (.set out-buf w/C_PTR 24 MemorySegment/NULL)
            (let [hr (int (.invokeWithArguments f-out (object-array [mft (int 0) (int 1) out-buf p-status])))]
              (cond
                (= hr mf-e-transform-need-more-input)
                (do
                  (when-not provides? (w/com-release! out-sample))
                  packets)

                (zero? hr)
                (let [res-sample (.get out-buf w/C_PTR 8)
                      pp-b       (.allocate tmp w/C_PTR)
                      ^MethodHandle f-contig (w/vtable-fn res-sample 41 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
                      _          (w/check-hr! (int (.invokeWithArguments f-contig (object-array [res-sample pp-b]))) "EncOut::ConvertToContiguous")
                      buf        (.get pp-b w/C_PTR 0)
                      pp-ptr     (.allocate tmp w/C_PTR)
                      p-len      (.allocate tmp w/C_INT)
                      ^MethodHandle f-lock   (w/vtable-fn buf 3 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
                      ^MethodHandle f-unlock (w/vtable-fn buf 4 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))]
                  (w/check-hr! (int (.invokeWithArguments f-lock (object-array [buf pp-ptr MemorySegment/NULL p-len]))) "EncOutBuf::Lock")
                  (let [n   (.get p-len w/C_INT 0)
                        src (.reinterpret (.get pp-ptr w/C_PTR 0) n)
                        out (byte-array n)]
                    (when (pos? n)
                      (MemorySegment/copy src w/C_BYTE 0 out 0 n))
                    (.invokeWithArguments f-unlock (object-array [buf]))
                    (w/com-release! buf)
                    (w/com-release! res-sample)
                    (recur (conj packets out))))

                :else
                (do
                  (when-not provides? (w/com-release! out-sample))
                  packets)))))))))

(defn destroy-h264-encoder!
  [{:keys [codec-api mft]}]
  (when codec-api
    (w/com-release! codec-api))
  (when mft
    (w/com-release! mft)))
