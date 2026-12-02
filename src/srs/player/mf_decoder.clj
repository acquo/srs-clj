(ns srs.player.mf-decoder
  "Pure Clojure Windows Media Foundation (mfplat.dll + ole32.dll) H.264 Video & AAC Audio Decoder
   via Java 21 Foreign Function & Memory API — zero FFmpeg/ffprobe dependency!"
  (:require [srs.hls.ts-muxer :as ts]
            [srs.player.win32 :as w])
  (:import [java.lang.foreign Arena FunctionDescriptor MemoryLayout MemorySegment SymbolLookup]
           [java.lang.invoke MethodHandle]))

(set! *warn-on-reflection* true)

(def ^:const mf-version                     0x00020070)
(def ^:const mfstartup-lite                 1)
(def ^:const clsctx-inproc-server           1)
(def ^:const mft-msg-begin-streaming        0x10000000)
(def ^:const mft-msg-start-of-stream        0x10000003)
(def ^:const mf-e-transform-stream-change   (unchecked-int 0xC00D6D61))
(def ^:const mf-e-transform-need-more-input (unchecked-int 0xC00D6D72))

(def ^:private aac-sample-rates
  [96000 88200 64000 48000 44100 32000 24000 22050 16000 12000 11025 8000 7350])

(defn- alloc-mf-guids
  [^Arena arena]
  {:clsid-h264   (w/alloc-guid arena 0x62ce7e72 0x4c71 0x4d20 [0xb1 0x5d 0x45 0x28 0x31 0xa8 0x7d 0x9d])
   :clsid-aac    (w/alloc-guid arena 0x32d186a7 0x218f 0x4c75 [0x88 0x76 0xdd 0x77 0x27 0x3a 0x89 0x99])
   :iid-mft      (w/alloc-guid arena 0xbf94c121 0x5b05 0x4e6f [0x80 0x00 0xba 0x59 0x89 0x61 0x41 0x4d])
   :mt-major     (w/alloc-guid arena 0x48eba18e 0xf8c9 0x4687 [0xbf 0x11 0x0a 0x74 0xc9 0xf9 0x6a 0x8f])
   :mt-subtype   (w/alloc-guid arena 0xf7e34c9a 0x42e8 0x4714 [0xb7 0x4b 0xcb 0x29 0xd7 0x2c 0x35 0xe5])
   :mt-frame-sz  (w/alloc-guid arena 0x1652c33d 0xd6b2 0x4012 [0xb8 0x34 0x72 0x03 0x08 0x49 0xa3 0x7d])
   :mt-stride    (w/alloc-guid arena 0x644b4e48 0x1e02 0x4516 [0xb0 0xeb 0xc0 0x1c 0xa9 0xd4 0x9a 0xc6])
   :mt-aud-ch    (w/alloc-guid arena 0x37e48bf5 0x645e 0x4c5b [0x89 0xde 0xad 0xa9 0xe2 0x9b 0x69 0x6a])
   :mt-aud-sr    (w/alloc-guid arena 0x5faeeae7 0x0290 0x4c31 [0x9e 0x8a 0xc5 0x34 0xf6 0x8d 0x9d 0xba])
   :mt-aud-bits  (w/alloc-guid arena 0xf2deb57f 0x40fa 0x4764 [0xaa 0x33 0xed 0x4f 0x2d 0x1f 0xf6 0x69])
   :mt-user-data (w/alloc-guid arena 0xb6bc765f 0x4c3b 0x40a4 [0xbd 0x51 0x25 0x35 0x75 0x11 0x73 0xcd])
   :mt-aac-pt    (w/alloc-guid arena 0xbfbabe79 0x7434 0x4d1c [0x94 0xf0 0x72 0xa3 0xb9 0xe1 0x71 0x88])
   :major-video  (w/alloc-guid arena 0x73646976 0x0000 0x0010 [0x80 0x00 0x00 0xaa 0x00 0x38 0x9b 0x71])
   :major-audio  (w/alloc-guid arena 0x73647561 0x0000 0x0010 [0x80 0x00 0x00 0xaa 0x00 0x38 0x9b 0x71])
   :sub-h264     (w/alloc-guid arena 0x34363248 0x0000 0x0010 [0x80 0x00 0x00 0xaa 0x00 0x38 0x9b 0x71])
   :sub-nv12     (w/alloc-guid arena 0x3231564e 0x0000 0x0010 [0x80 0x00 0x00 0xaa 0x00 0x38 0x9b 0x71])
   :sub-aac      (w/alloc-guid arena 0x00001610 0x0000 0x0010 [0x80 0x00 0x00 0xaa 0x00 0x38 0x9b 0x71])
   :sub-pcm      (w/alloc-guid arena 0x00000001 0x0000 0x0010 [0x80 0x00 0x00 0xaa 0x00 0x38 0x9b 0x71])})

(defn- guid-eq?
  [^MemorySegment a ^MemorySegment b]
  (and (= (.get a w/C_LONG 0) (.get b w/C_LONG 0))
       (= (.get a w/C_LONG 8) (.get b w/C_LONG 8))))

(defn init-mf!
  "Initialize COM and Windows Media Foundation (mfplat.dll)."
  [^Arena arena]
  (let [ole32  (SymbolLookup/libraryLookup "ole32.dll" arena)
        mfplat (SymbolLookup/libraryLookup "mfplat.dll" arena)
        f-co-init (w/lookup-fn ole32 "CoInitializeEx"
                               (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT])))
        f-co-create (w/lookup-fn ole32 "CoCreateInstance"
                                 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_INT w/C_PTR w/C_PTR])))
        f-mf-start (w/lookup-fn mfplat "MFStartup"
                                (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_INT w/C_INT])))
        f-mf-shut  (w/lookup-fn mfplat "MFShutdown"
                                (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [])))
        f-create-mt (w/lookup-fn mfplat "MFCreateMediaType"
                                 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        f-create-sample (w/lookup-fn mfplat "MFCreateSample"
                                     (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        f-create-buf (w/lookup-fn mfplat "MFCreateMemoryBuffer"
                                  (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_INT w/C_PTR])))]
    ;; COINIT_MULTITHREADED (0) — ignore RPC_E_CHANGED_MODE if already initialized
    (.invokeWithArguments f-co-init (object-array [MemorySegment/NULL (int 0)]))
    (w/check-hr! (int (.invokeWithArguments f-mf-start (object-array [(int mf-version) (int mfstartup-lite)])))
                 "MFStartup")
    {:arena          arena
     :guids          (alloc-mf-guids arena)
     :co-create      f-co-create
     :mf-shutdown    f-mf-shut
     :create-mt      f-create-mt
     :create-sample  f-create-sample
     :create-buf     f-create-buf}))

(defn shutdown-mf!
  [{:keys [^MethodHandle mf-shutdown]}]
  (try (.invokeWithArguments mf-shutdown (object-array [])) (catch Exception _ nil)))

;; --- IMFAttributes / IMFMediaType helpers ---

(defn- attr-set-guid! [^MemorySegment mt ^MemorySegment k ^MemorySegment v]
  (let [^MethodHandle f (w/vtable-fn mt 24 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k v]))) "SetGUID")))

(defn- attr-set-u32! [^MemorySegment mt ^MemorySegment k ^long v]
  (let [^MethodHandle f (w/vtable-fn mt 21 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_INT])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k (int v)]))) "SetUINT32")))

(defn- attr-set-u64! [^MemorySegment mt ^MemorySegment k ^long v]
  (let [^MethodHandle f (w/vtable-fn mt 22 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_LONG])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k v]))) "SetUINT64")))

(defn- attr-set-blob! [^MemorySegment mt ^MemorySegment k ^MemorySegment buf ^long len]
  (let [^MethodHandle f (w/vtable-fn mt 26 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_INT])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k buf (int len)]))) "SetBlob")))

(defn- attr-get-guid [^Arena arena ^MemorySegment mt ^MemorySegment k]
  (let [out (.allocate arena 16 4)
        ^MethodHandle f (w/vtable-fn mt 10 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        hr (int (.invokeWithArguments f (object-array [mt k out])))]
    (when (zero? hr) out)))

(defn- attr-get-u32 [^Arena arena ^MemorySegment mt ^MemorySegment k]
  (let [out (.allocate arena w/C_INT)
        ^MethodHandle f (w/vtable-fn mt 7 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        hr (int (.invokeWithArguments f (object-array [mt k out])))]
    (when (zero? hr) (.get out w/C_INT 0))))

(defn- attr-get-u64 [^Arena arena ^MemorySegment mt ^MemorySegment k]
  (let [out (.allocate arena w/C_LONG)
        ^MethodHandle f (w/vtable-fn mt 8 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        hr (int (.invokeWithArguments f (object-array [mt k out])))]
    (when (zero? hr) (.get out w/C_LONG 0))))

;; --- IMFSample / IMFMediaBuffer helpers ---

(defn- make-input-sample!
  [{:keys [^MethodHandle create-sample ^MethodHandle create-buf]} ^Arena tmp-arena ^bytes data ^long ts-ms]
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
        ^MethodHandle f-settime (w/vtable-fn sample 36 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG])))]
    (w/check-hr! (int (.invokeWithArguments f-lock (object-array [buf pp-ptr MemorySegment/NULL MemorySegment/NULL]))) "Buffer::Lock")
    (let [dst (.reinterpret (.get pp-ptr w/C_PTR 0) n)]
      (MemorySegment/copy data 0 dst w/C_BYTE 0 n))
    (w/check-hr! (int (.invokeWithArguments f-unlock (object-array [buf]))) "Buffer::Unlock")
    (w/check-hr! (int (.invokeWithArguments f-setlen (object-array [buf (int n)]))) "Buffer::SetCurrentLength")
    (w/check-hr! (int (.invokeWithArguments f-addbuf (object-array [sample buf]))) "Sample::AddBuffer")
    (.invokeWithArguments f-settime (object-array [sample (* ts-ms 10000)]))
    (w/com-release! buf)
    sample))

(defn- make-empty-output-sample!
  [{:keys [^MethodHandle create-sample ^MethodHandle create-buf]} ^Arena tmp-arena ^long buf-size]
  (let [pp-s   (.allocate tmp-arena w/C_PTR)
        pp-b   (.allocate tmp-arena w/C_PTR)
        _      (w/check-hr! (int (.invokeWithArguments create-sample (object-array [pp-s]))) "MFCreateSample(out)")
        sample (.get pp-s w/C_PTR 0)
        _      (w/check-hr! (int (.invokeWithArguments create-buf (object-array [(int (max 4096 buf-size)) pp-b]))) "MFCreateMemoryBuffer(out)")
        buf    (.get pp-b w/C_PTR 0)
        ^MethodHandle f-addbuf (w/vtable-fn sample 42 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))]
    (w/check-hr! (int (.invokeWithArguments f-addbuf (object-array [sample buf]))) "Sample::AddBuffer(out)")
    (w/com-release! buf)
    sample))

(defn- extract-sample-bytes!
  ^bytes [^Arena tmp-arena ^MemorySegment sample]
  (let [pp-b (.allocate tmp-arena w/C_PTR)
        ^MethodHandle f-contig (w/vtable-fn sample 41 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))]
    (w/check-hr! (int (.invokeWithArguments f-contig (object-array [sample pp-b]))) "Sample::ConvertToContiguousBuffer")
    (let [buf    (.get pp-b w/C_PTR 0)
          pp-ptr (.allocate tmp-arena w/C_PTR)
          p-len  (.allocate tmp-arena w/C_INT)
          ^MethodHandle f-lock   (w/vtable-fn buf 3 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
          ^MethodHandle f-unlock (w/vtable-fn buf 4 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))]
      (w/check-hr! (int (.invokeWithArguments f-lock (object-array [buf pp-ptr MemorySegment/NULL p-len]))) "OutBuffer::Lock")
      (let [n   (.get p-len w/C_INT 0)
            src (.reinterpret (.get pp-ptr w/C_PTR 0) n)
            out (byte-array n)]
        (when (pos? n)
          (MemorySegment/copy src w/C_BYTE 0 out 0 n))
        (.invokeWithArguments f-unlock (object-array [buf]))
        (w/com-release! buf)
        out))))

(defn- select-output-type!
  "Enumerate IMFTransform::GetOutputAvailableType(0, idx) until pred matches, then SetOutputType(0)."
  [^Arena tmp-arena ^MemorySegment mft pred]
  (let [^MethodHandle f-get-out (w/vtable-fn mft 14 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT w/C_PTR])))
        ^MethodHandle f-set-out (w/vtable-fn mft 16 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
        pp-mt (.allocate tmp-arena w/C_PTR)]
    (loop [idx 0]
      (let [hr (int (.invokeWithArguments f-get-out (object-array [mft (int 0) (int idx) pp-mt])))]
        (when (neg? hr)
          (throw (ex-info "No matching Media Foundation output type found" {:checked idx})))
        (let [mt (.get pp-mt w/C_PTR 0)]
          (if (pred mt)
            (do
              (w/check-hr! (int (.invokeWithArguments f-set-out (object-array [mft (int 0) mt (int 0)]))) "SetOutputType")
              mt)
            (do
              (w/com-release! mt)
              (recur (inc idx)))))))))

(defn- get-output-stream-info
  [^Arena tmp-arena ^MemorySegment mft]
  (let [info (.allocate tmp-arena 16 4)
        ^MethodHandle f (w/vtable-fn mft 7 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mft (int 0) info]))) "GetOutputStreamInfo")
    {:flags    (.get info w/C_INT 0)
     :cb-size  (.get info w/C_INT 4)}))

;; --- Fast NV12 -> RGBA / BGRA conversion ---

(defn nv12->pixels!
  "Fast NV12 (Y plane + interleaved UV plane) to tightly-packed RGBA or BGRA byte[]."
  ^bytes [^bytes nv12 src-w src-h stride dst-w dst-h bgra?]
  (let [sw     (int src-w)
        sh     (int src-h)
        st     (int stride)
        dw     (int dst-w)
        dh     (int dst-h)
        out    (byte-array (* dw dh 4))
        uv-off (* st sh)
        nv-len (alength nv12)
        bgra-b (boolean bgra?)
        same?  (and (== sw dw) (== sh dh))]
    (loop [y (int 0)]
      (when (< y dh)
        (let [sy    (if same? y (quot (* y sh) dh))
              y-row (* sy st)
              u-row (+ uv-off (* (unsigned-bit-shift-right sy 1) st))
              d-row (* y dw 4)]
          (loop [x (int 0)]
            (when (< x dw)
              (let [sx  (if same? x (quot (* x sw) dw))
                    yi  (+ y-row sx)
                    uvi (+ u-row (bit-and sx (int -2)))
                    Y   (if (< yi nv-len) (bit-and (int (aget nv12 yi)) 0xFF) 16)
                    U   (if (< uvi nv-len) (bit-and (int (aget nv12 uvi)) 0xFF) 128)
                    V   (if (< (inc uvi) nv-len) (bit-and (int (aget nv12 (inc uvi))) 0xFF) 128)
                    c   (- Y 16)
                    d   (- U 128)
                    e   (- V 128)
                    r0  (bit-shift-right (+ (* 298 c) (* 409 e) 128) 8)
                    g0  (bit-shift-right (+ (* 298 c) (* -100 d) (* -208 e) 128) 8)
                    b0  (bit-shift-right (+ (* 298 c) (* 516 d) 128) 8)
                    r   (if (< r0 0) 0 (if (> r0 255) 255 r0))
                    g   (if (< g0 0) 0 (if (> g0 255) 255 g0))
                    b   (if (< b0 0) 0 (if (> b0 255) 255 b0))
                    di  (+ d-row (bit-shift-left x 2))]
                (if bgra-b
                  (do
                    (aset-byte out di       (unchecked-byte b))
                    (aset-byte out (+ di 1) (unchecked-byte g))
                    (aset-byte out (+ di 2) (unchecked-byte r))
                    (aset-byte out (+ di 3) (unchecked-byte 255)))
                  (do
                    (aset-byte out di       (unchecked-byte r))
                    (aset-byte out (+ di 1) (unchecked-byte g))
                    (aset-byte out (+ di 2) (unchecked-byte b))
                    (aset-byte out (+ di 3) (unchecked-byte 255))))
                (recur (unchecked-inc-int x)))))
          (recur (unchecked-inc-int y)))))
    out))

;; --- H.264 Video MFT ---

(defn create-h264-decoder!
  "Create a Microsoft H.264 Media Foundation MFT decoder."
  [{:keys [^Arena arena guids ^MethodHandle co-create ^MethodHandle create-mt] :as mf} width height]
  (let [pp-mft (.allocate arena w/C_PTR)
        _      (w/check-hr! (int (.invokeWithArguments co-create
                                                       (object-array [(:clsid-h264 guids) MemorySegment/NULL
                                                                      (int clsctx-inproc-server) (:iid-mft guids) pp-mft])))
                            "CoCreateInstance(CMSH264DecoderMFT)")
        mft    (.get pp-mft w/C_PTR 0)
        pp-mt  (.allocate arena w/C_PTR)
        _      (w/check-hr! (int (.invokeWithArguments create-mt (object-array [pp-mt]))) "MFCreateMediaType(H264)")
        in-mt  (.get pp-mt w/C_PTR 0)]
    (attr-set-guid! in-mt (:mt-major guids) (:major-video guids))
    (attr-set-guid! in-mt (:mt-subtype guids) (:sub-h264 guids))
    (when (and width height)
      (attr-set-u64! in-mt (:mt-frame-sz guids) (bit-or (bit-shift-left (long width) 32) (long height))))
    (let [^MethodHandle f-set-in (w/vtable-fn mft 15 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
          ^MethodHandle f-msg    (w/vtable-fn mft 23 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_LONG])))]
      (w/check-hr! (int (.invokeWithArguments f-set-in (object-array [mft (int 0) in-mt (int 0)]))) "H264::SetInputType")
      (w/com-release! in-mt)
      (let [out-mt (select-output-type! arena mft
                                        (fn [mt]
                                          (when-let [sub (attr-get-guid arena mt (:mt-subtype guids))]
                                            (guid-eq? sub (:sub-nv12 guids)))))
            fsz    (attr-get-u64 arena out-mt (:mt-frame-sz guids))
            out-w  (if fsz (unsigned-bit-shift-right fsz 32) (long (or width 640)))
            out-h  (if fsz (bit-and fsz 0xFFFFFFFF) (long (or height 480)))
            stride (long (or (attr-get-u32 arena out-mt (:mt-stride guids)) out-w))]
        (w/com-release! out-mt)
        (.invokeWithArguments f-msg (object-array [mft (int mft-msg-begin-streaming) (long 0)]))
        (.invokeWithArguments f-msg (object-array [mft (int mft-msg-start-of-stream) (long 0)]))
        {:mf       mf
         :mft      mft
         :out-info (atom {:width out-w :height out-h :stride stride :stream-info (get-output-stream-info arena mft)})
         :f-in     (w/vtable-fn mft 24 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
         :f-out    (w/vtable-fn mft 25 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT w/C_PTR w/C_PTR])))}))))

(defn- handle-video-stream-change!
  [{:keys [mf mft out-info]} ^Arena tmp-arena]
  (let [guids  (:guids mf)
        out-mt (select-output-type! tmp-arena mft
                                    (fn [mt]
                                      (when-let [sub (attr-get-guid tmp-arena mt (:mt-subtype guids))]
                                        (guid-eq? sub (:sub-nv12 guids)))))
        fsz    (attr-get-u64 tmp-arena out-mt (:mt-frame-sz guids))
        out-w  (if fsz (unsigned-bit-shift-right fsz 32) (:width @out-info))
        out-h  (if fsz (bit-and fsz 0xFFFFFFFF) (:height @out-info))
        stride (long (or (attr-get-u32 tmp-arena out-mt (:mt-stride guids)) out-w))]
    (w/com-release! out-mt)
    (reset! out-info {:width out-w :height out-h :stride stride :stream-info (get-output-stream-info tmp-arena mft)})))

(defn decode-h264-frame!
  "Feed an Annex-B H.264 frame to the MFT and return a vector of decoded RGBA/BGRA byte[] frames."
  [{:keys [mf mft out-info ^MethodHandle f-in ^MethodHandle f-out] :as dec} ^bytes annex-b ts-ms dst-w dst-h bgra?]
  (with-open [tmp (Arena/ofConfined)]
    (let [in-sample (make-input-sample! mf tmp annex-b (long ts-ms))]
      (try
        (.invokeWithArguments f-in (object-array [mft (int 0) in-sample (int 0)]))
        (finally
          (w/com-release! in-sample)))
      (let [out-buf  (.allocate tmp 32 8)
            p-status (.allocate tmp w/C_INT)]
        (loop [frames []]
          (let [{:keys [width height stride stream-info]} @out-info
                provides? (not= 0 (bit-and (long (:flags stream-info)) 0x300))
                ^MemorySegment out-sample (if provides?
                                            MemorySegment/NULL
                                            (make-empty-output-sample! mf tmp (max (:cb-size stream-info) (* stride height 2))))]
            (.set out-buf w/C_INT 0 (int 0))
            (.set out-buf w/C_PTR 8 out-sample)
            (.set out-buf w/C_INT 16 (int 0))
            (.set out-buf w/C_PTR 24 MemorySegment/NULL)
            (let [hr (int (.invokeWithArguments f-out (object-array [mft (int 0) (int 1) out-buf p-status])))]
              (cond
                (= hr mf-e-transform-stream-change)
                (do
                  (when-not provides? (w/com-release! out-sample))
                  (handle-video-stream-change! dec tmp)
                  (recur frames))

                (= hr mf-e-transform-need-more-input)
                (do
                  (when-not provides? (w/com-release! out-sample))
                  frames)

                (zero? hr)
                (let [res-sample (.get out-buf w/C_PTR 8)
                      nv12       (extract-sample-bytes! tmp res-sample)
                      pixels     (nv12->pixels! nv12 (long width) (long height) (long stride) (long dst-w) (long dst-h) bgra?)]
                  (w/com-release! res-sample)
                  (recur (conj frames pixels)))

                :else
                (do
                  (when-not provides? (w/com-release! out-sample))
                  frames)))))))))

;; --- AAC Audio MFT ---

(defn create-aac-decoder!
  "Create a Microsoft AAC Media Foundation MFT decoder using GetInputAvailableType(0, 0)
   (MFAudioFormat_AAC = 0x1610) with raw AAC payload + 12-byte HEAACWAVEINFO + AudioSpecificConfig."
  [{:keys [^Arena arena guids ^MethodHandle co-create] :as mf} ^bytes aac-seq-payload]
  (let [cfg      (ts/parse-aac-config aac-seq-payload)
        sr       (nth aac-sample-rates (:sample-rate-idx cfg) 44100)
        ch       (max 1 (long (:channel-cfg cfg)))
        asc-len  (max 0 (- (alength aac-seq-payload) 2))
        ud-len   (+ 12 asc-len)
        ud-seg   (.allocate arena ud-len 2)
        _        (when (pos? asc-len)
                   (MemorySegment/copy aac-seq-payload 2 ud-seg w/C_BYTE 12 asc-len))
        pp-mft   (.allocate arena w/C_PTR)
        _        (w/check-hr! (int (.invokeWithArguments co-create
                                                         (object-array [(:clsid-aac guids) MemorySegment/NULL
                                                                        (int clsctx-inproc-server) (:iid-mft guids) pp-mft])))
                              "CoCreateInstance(CMSAACDecMFT)")
        mft      (.get pp-mft w/C_PTR 0)
        ^MethodHandle f-in-avail (w/vtable-fn mft 13 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT w/C_PTR])))
        ^MethodHandle f-set-in   (w/vtable-fn mft 15 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
        ^MethodHandle f-msg      (w/vtable-fn mft 23 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_LONG])))
        pp-mt    (.allocate arena w/C_PTR)
        _        (w/check-hr! (int (.invokeWithArguments f-in-avail (object-array [mft (int 0) (int 0) pp-mt])))
                              "AAC::GetInputAvailableType(0)")
        in-mt    (.get pp-mt w/C_PTR 0)]
    (attr-set-u32!  in-mt (:mt-aud-sr guids) sr)
    (attr-set-u32!  in-mt (:mt-aud-ch guids) ch)
    (attr-set-u32!  in-mt (:mt-aud-bits guids) 16)
    (attr-set-u32!  in-mt (:mt-aac-pt guids) 0)
    (attr-set-blob! in-mt (:mt-user-data guids) ud-seg ud-len)
    (w/check-hr! (int (.invokeWithArguments f-set-in (object-array [mft (int 0) in-mt (int 0)]))) "AAC::SetInputType")
    (w/com-release! in-mt)
    (let [out-mt (select-output-type! arena mft
                                      (fn [mt]
                                        (and (when-let [sub (attr-get-guid arena mt (:mt-subtype guids))]
                                               (guid-eq? sub (:sub-pcm guids)))
                                             (= 16 (attr-get-u32 arena mt (:mt-aud-bits guids))))))
          out-sr (long (or (attr-get-u32 arena out-mt (:mt-aud-sr guids)) sr))
          out-ch (long (or (attr-get-u32 arena out-mt (:mt-aud-ch guids)) ch))]
      (w/com-release! out-mt)
      (.invokeWithArguments f-msg (object-array [mft (int mft-msg-begin-streaming) (long 0)]))
      (.invokeWithArguments f-msg (object-array [mft (int mft-msg-start-of-stream) (long 0)]))
      {:mf          mf
       :mft         mft
       :aac-cfg     cfg
       :sample-rate out-sr
       :channels    out-ch
       :out-info    (atom {:stream-info (get-output-stream-info arena mft)})
       :f-in        (w/vtable-fn mft 24 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
       :f-out       (w/vtable-fn mft 25 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT w/C_PTR w/C_PTR])))})))

(defn decode-aac-frame!
  "Feed FLV raw AAC audio payload (bytes 2..end) to AAC MFT (RAW_AAC1) and return 16-bit PCM byte[] chunks."
  [{:keys [mf mft out-info ^MethodHandle f-in ^MethodHandle f-out]} ^bytes flv-audio-payload ts-ms]
  (let [raw-len (- (alength flv-audio-payload) 2)]
    (if-not (pos? raw-len)
      []
      (let [raw (byte-array raw-len)]
        (System/arraycopy flv-audio-payload 2 raw 0 raw-len)
        (with-open [tmp (Arena/ofConfined)]
          (let [in-sample (make-input-sample! mf tmp raw (long ts-ms))]
            (try
              (.invokeWithArguments f-in (object-array [mft (int 0) in-sample (int 0)]))
              (finally
                (w/com-release! in-sample)))
            (let [out-buf  (.allocate tmp 32 8)
                  p-status (.allocate tmp w/C_INT)]
              (loop [chunks []]
                (let [{:keys [stream-info]} @out-info
                      provides?  (not= 0 (bit-and (long (:flags stream-info)) 0x300))
                      ^MemorySegment out-sample (if provides?
                                                  MemorySegment/NULL
                                                  (make-empty-output-sample! mf tmp (max 16384 (:cb-size stream-info))))]
                  (.set out-buf w/C_INT 0 (int 0))
                  (.set out-buf w/C_PTR 8 out-sample)
                  (.set out-buf w/C_INT 16 (int 0))
                  (.set out-buf w/C_PTR 24 MemorySegment/NULL)
                  (let [hr (int (.invokeWithArguments f-out (object-array [mft (int 0) (int 1) out-buf p-status])))]
                    (cond
                      (= hr mf-e-transform-stream-change)
                      (do
                        (when-not provides? (w/com-release! out-sample))
                        (let [guids  (:guids mf)
                              out-mt (select-output-type! tmp mft
                                                          (fn [mt]
                                                            (and (when-let [sub (attr-get-guid tmp mt (:mt-subtype guids))]
                                                                   (guid-eq? sub (:sub-pcm guids)))
                                                                 (= 16 (attr-get-u32 tmp mt (:mt-aud-bits guids))))))]
                          (w/com-release! out-mt)
                          (reset! out-info {:stream-info (get-output-stream-info tmp mft)}))
                        (recur chunks))

                      (= hr mf-e-transform-need-more-input)
                      (do
                        (when-not provides? (w/com-release! out-sample))
                        chunks)

                      (zero? hr)
                      (let [res-sample (.get out-buf w/C_PTR 8)
                            pcm        (extract-sample-bytes! tmp res-sample)]
                        (w/com-release! res-sample)
                        (recur (conj chunks pcm)))

                      :else
                      (do
                        (when-not provides? (w/com-release! out-sample))
                        chunks))))))))))))

(defn destroy-decoder!
  [{:keys [mft]}]
  (when mft
    (w/com-release! mft)))

(defn probe-h264-dimensions!
  "Decode the first H.264 keyframe + DRAIN with a temporary Media Foundation MFT to read exact SPS [width height]."
  [^bytes avc-seq-payload ^bytes keyframe-payload]
  (when (and avc-seq-payload keyframe-payload)
    (when-let [cfg (ts/parse-avc-config avc-seq-payload)]
      (when-let [annex-b (ts/avc-rtmp->annex-b keyframe-payload cfg true)]
        (with-open [a (Arena/ofConfined)]
          (let [mf-ctx (init-mf! a)
                dec    (create-h264-decoder! mf-ctx 640 480)
                mft    (:mft dec)
                ^MethodHandle f-in  (:f-in dec)
                ^MethodHandle f-out (:f-out dec)
                ^MethodHandle f-msg (w/vtable-fn mft 23 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_LONG])))]
            (try
              (let [in-s (make-input-sample! mf-ctx a annex-b 0)]
                (.invokeWithArguments f-in (object-array [mft (int 0) in-s (int 0)]))
                (w/com-release! in-s))
              ;; MFT_MESSAGE_COMMAND_DRAIN (0x00000001) forces immediate STREAM_CHANGE with exact SPS dimensions
              (.invokeWithArguments f-msg (object-array [mft (int 0x00000001) (long 0)]))
              (let [{:keys [stream-info]} @(:out-info dec)
                    provides? (not= 0 (bit-and (long (:flags stream-info)) 0x300))
                    ^MemorySegment out-s (if provides?
                                           MemorySegment/NULL
                                           (make-empty-output-sample! mf-ctx a (max 1048576 (:cb-size stream-info))))
                    out-buf  (.allocate a 32 8)
                    p-status (.allocate a w/C_INT)]
                (try
                  (.set out-buf w/C_INT 0 (int 0))
                  (.set out-buf w/C_PTR 8 out-s)
                  (.set out-buf w/C_INT 16 (int 0))
                  (.set out-buf w/C_PTR 24 MemorySegment/NULL)
                  (let [hr (int (.invokeWithArguments f-out (object-array [mft (int 0) (int 1) out-buf p-status])))]
                    (when (= hr mf-e-transform-stream-change)
                      (handle-video-stream-change! dec a)))
                  (finally
                    (when-not provides? (w/com-release! out-s)))))
              (let [{:keys [width height]} @(:out-info dec)]
                (when (and (pos? (long width)) (pos? (long height)))
                  [(long width) (long height)]))
              (finally
                (destroy-decoder! dec)
                (shutdown-mf! mf-ctx)))))))))
