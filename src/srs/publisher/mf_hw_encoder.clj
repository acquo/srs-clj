(ns srs.publisher.mf-hw-encoder
  "Pure Clojure + Java 21 FFM Zero-Copy GPU Hardware H.264 Encoder (NVENC / Intel QSV / AMD AMF)
   via Windows Media Foundation IMFDXGIDeviceManager + MFCreateDXGISurfaceBuffer.
   Pixels stay 100% in GPU VRAM from DXGI capture through D3D11 VideoProcessor to Hardware H.264 MFT;
   only the tiny compressed H.264 Annex-B bitstream ever touches CPU memory!"
  (:require [srs.player.mf-decoder :as mf]
            [srs.player.win32 :as w])
  (:import [java.lang.foreign Arena FunctionDescriptor MemoryLayout MemorySegment SymbolLookup]
           [java.lang.invoke MethodHandle]))

(set! *warn-on-reflection* true)

(def ^:const mft-enum-flag-hardware      0x00000004)
(def ^:const mft-enum-flag-sortandfilter 0x00000040)
(def ^:const mft-msg-set-d3d-manager     0x00000002)
(def ^:const mft-msg-begin-streaming     0x10000000)
(def ^:const mft-msg-start-of-stream     0x10000003)
(def ^:const me-transform-need-input     601)
(def ^:const me-transform-have-output    602)
(def ^:const mf-e-no-events-available    (unchecked-int 0xC00D3E80))
(def ^:const mf-e-transform-need-more    (unchecked-int 0xC00D6D72))

(defn- alloc-hw-guids [^Arena arena]
  {:cat-vid-enc      (w/alloc-guid arena 0xf79eac7d 0xe545 0x4387 [0xbd 0xee 0xd6 0x47 0xd7 0xbd 0xe4 0x2a])
   :iid-imftransform (w/alloc-guid arena 0xbf94c121 0x5b05 0x4e6f [0x80 0x00 0xba 0x59 0x89 0x61 0x41 0x4d])
   :iid-event-gen    (w/alloc-guid arena 0x2cd0bd52 0xbcd5 0x4b89 [0xb6 0x2c 0xea 0xdc 0x0c 0x03 0x1e 0x7d])
   :iid-codec-api    (w/alloc-guid arena 0x901db4c7 0x31ce 0x41a2 [0x85 0xdc 0x8f 0xa0 0xbf 0x41 0xb8 0xda])
   :iid-tex2d        (w/alloc-guid arena 0x6f15aaf2 0xd208 0x4e89 [0x9a 0xb4 0x48 0x95 0x35 0xd3 0x4f 0x9c])
   :attr-async       (w/alloc-guid arena 0xf81a699a 0x649a 0x497d [0x8c 0x73 0x29 0xf8 0xfe 0xd6 0xad 0x7a])
   :attr-async-unlk  (w/alloc-guid arena 0xe5666d6b 0x3422 0x4eb6 [0xa4 0x21 0xda 0x7d 0xb1 0xf8 0xe2 0x07])
   :api-mean-br      (w/alloc-guid arena 0xf7222374 0x2144 0x4815 [0xb5 0x50 0xa3 0x7f 0x8e 0x12 0xee 0x52])
   :api-force-kf     (w/alloc-guid arena 0x398c1b98 0x8353 0x475a [0x9e 0xf2 0x8f 0x26 0x5d 0x26 0x03 0x45])
   :api-gop-size     (w/alloc-guid arena 0x9561c3e8 0xea9e 0x4435 [0x9b 0x1e 0xa9 0x3e 0x69 0x18 0x94 0xd8])
   :mt-avg-bitrate   (w/alloc-guid arena 0x20332624 0xfb0d 0x4d9e [0xbd 0x0d 0xcb 0xf6 0x78 0x6c 0x10 0x2e])
   :mt-frame-rate    (w/alloc-guid arena 0xc459a2e8 0x3d2c 0x4e44 [0xb1 0x32 0xfe 0xe5 0x15 0x6c 0x7b 0xb0])
   :mt-interlace     (w/alloc-guid arena 0xe2724bb8 0xe676 0x4806 [0xb4 0xb2 0xa8 0xd6 0xef 0xb4 0x4c 0xcd])
   :mt-profile       (w/alloc-guid arena 0xad76a80b 0x2d5c 0x4e0b [0xb3 0x75 0x64 0xe5 0x20 0x13 0x70 0x36])})

(defn- attr-set-guid! [^MemorySegment mt ^MemorySegment k ^MemorySegment v]
  (let [^MethodHandle f (w/vtable-fn mt 24 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k v]))) "SetGUID")))

(defn- attr-set-u32! [^MemorySegment mt ^MemorySegment k ^long v]
  (let [^MethodHandle f (w/vtable-fn mt 21 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_INT])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k (int v)]))) "SetUINT32")))

(defn- attr-set-u64! [^MemorySegment mt ^MemorySegment k ^long v]
  (let [^MethodHandle f (w/vtable-fn mt 22 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_LONG])))]
    (w/check-hr! (int (.invokeWithArguments f (object-array [mt k v]))) "SetUINT64")))

(defn- attr-get-u32 [^Arena tmp ^MemorySegment mt ^MemorySegment k]
  (let [p-val (.allocate tmp w/C_INT)
        ^MethodHandle f (w/vtable-fn mt 7 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        hr    (int (.invokeWithArguments f (object-array [mt k p-val])))]
    (when (zero? hr) (.get p-val w/C_INT 0))))

(defn- codec-set-ui4!
  [{:keys [codec-api ^MethodHandle f-set-val]} ^MemorySegment api-guid val-u32]
  (if (and codec-api f-set-val api-guid)
    (with-open [tmp (Arena/ofConfined)]
      (let [variant (.allocate tmp 24 8)]
        (.set variant w/C_SHORT 0 (short 19))
        (.set variant w/C_INT 8 (int (long val-u32)))
        (zero? (int (.invokeWithArguments f-set-val (object-array [codec-api api-guid variant]))))))
    false))

(defn set-bitrate! [encoder new-bps]
  (codec-set-ui4! encoder (:api-mean-br encoder) new-bps))

(defn force-keyframe! [encoder]
  (codec-set-ui4! encoder (:api-force-kf encoder) 1))

(defn create-hw-h264-encoder!
  "Create a Zero-Copy Hardware H.264 MFT (NVENC / Intel QSV / AMD AMF) bound to `d3d11-device`
   via IMFDXGIDeviceManager. Accepts VRAM ID3D11Texture2D(NV12) directly via MFCreateDXGISurfaceBuffer."
  [mf-ctx ^MemorySegment d3d11-device width height fps bitrate-bps]
  (let [^Arena arena (:arena mf-ctx)
        guids        (alloc-hw-guids arena)
        mfplat-lib   (SymbolLookup/libraryLookup "mfplat.dll" arena)
        ole32-lib    (SymbolLookup/libraryLookup "ole32.dll" arena)
        f-dxgi-mgr   (w/lookup-fn mfplat-lib "MFCreateDXGIDeviceManager"
                                  (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        f-dxgi-buf   (w/lookup-fn mfplat-lib "MFCreateDXGISurfaceBuffer"
                                  (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_INT w/C_INT w/C_PTR])))
        f-mft-enum   (w/lookup-fn mfplat-lib "MFTEnumEx"
                                  (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-cotaskfree (w/lookup-fn ole32-lib "CoTaskMemFree"
                                  (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR])))
        {:keys [^MethodHandle create-mt guids-mf]} {:create-mt (:create-mt mf-ctx) :guids-mf (:guids mf-ctx)}]
    (with-open [tmp (Arena/ofConfined)]
      ;; 1. Create IMFDXGIDeviceManager & bind our D3D11 Hardware Device
      (let [p-tok    (.allocate tmp w/C_INT)
            pp-mgr   (.allocate tmp w/C_PTR)
            _        (w/check-hr! (int (.invokeWithArguments f-dxgi-mgr (object-array [p-tok pp-mgr]))) "MFCreateDXGIDeviceManager")
            tok      (.get p-tok w/C_INT 0)
            dxgi-mgr (.get pp-mgr w/C_PTR 0)
            ^MethodHandle f-reset (w/vtable-fn dxgi-mgr 7 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_INT])))
            _        (w/check-hr! (int (.invokeWithArguments f-reset (object-array [dxgi-mgr d3d11-device (int tok)]))) "ResetDevice")

            ;; 2. Enumerate Hardware H.264 Video Encoders (NVENC / QSV / AMF)
            out-reg  (.allocate tmp 32 8)
            _        (do (MemorySegment/copy ^MemorySegment (:major-video guids-mf) 0 out-reg 0 16)
                         (MemorySegment/copy ^MemorySegment (:sub-h264 guids-mf) 0 out-reg 16 16))
            pp-acts  (.allocate tmp w/C_PTR)
            p-cnt    (.allocate tmp w/C_INT)
            _        (w/check-hr! (int (.invokeWithArguments f-mft-enum
                                                             (object-array [(:cat-vid-enc guids)
                                                                            (int (bit-or mft-enum-flag-hardware mft-enum-flag-sortandfilter))
                                                                            MemorySegment/NULL out-reg pp-acts p-cnt])))
                                  "MFTEnumEx(HARDWARE H.264)")
            cnt      (.get p-cnt w/C_INT 0)
            _        (when (zero? cnt)
                       (w/com-release! dxgi-mgr)
                       (throw (ex-info "No Hardware H.264 MFT found on this GPU" {})))
            acts-arr (.reinterpret (.get pp-acts w/C_PTR 0) (* 8 cnt))
            act0     (.get acts-arr w/C_PTR 0)
            pp-mft   (.allocate tmp w/C_PTR)
            ^MethodHandle f-activate (w/vtable-fn act0 33 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
            _        (w/check-hr! (int (.invokeWithArguments f-activate (object-array [act0 (:iid-imftransform guids) pp-mft])))
                                  "IMFActivate::ActivateObject(HW H.264 MFT)")
            mft      (.get pp-mft w/C_PTR 0)
            _        (do (dotimes [i cnt] (w/com-release! (.get acts-arr w/C_PTR (* 8 i))))
                         (.invokeWithArguments f-cotaskfree (object-array [(.get pp-acts w/C_PTR 0)])))

            ;; 3. Check if Async MFT (NVENC is Async!) and unlock MF_TRANSFORM_ASYNC_UNLOCK = 1
            pp-attrs (.allocate tmp w/C_PTR)
            ^MethodHandle f-gattr (w/vtable-fn mft 8 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
            async?   (if (zero? (int (.invokeWithArguments f-gattr (object-array [mft pp-attrs]))))
                       (let [attrs (.get pp-attrs w/C_PTR 0)
                             is-a? (= 1 (or (attr-get-u32 tmp attrs (:attr-async guids)) 0))]
                         (when is-a?
                           (attr-set-u32! attrs (:attr-async-unlk guids) 1))
                         (w/com-release! attrs)
                         is-a?)
                       false)

            ;; 4. Bind IMFDXGIDeviceManager to Hardware MFT (Zero-Copy VRAM bridge!)
            ^MethodHandle f-msg (w/vtable-fn mft 23 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_LONG])))
            _        (w/check-hr! (int (.invokeWithArguments f-msg (object-array [mft (int mft-msg-set-d3d-manager) (.address dxgi-mgr)])))
                                  "MFT_MESSAGE_SET_D3D_MANAGER")

            ;; 5. Configure Output Type (H.264) & Input Type (NV12)
            ^MethodHandle f-set-out (w/vtable-fn mft 16 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
            ^MethodHandle f-set-in  (w/vtable-fn mft 15 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
            packed-sz (bit-or (bit-shift-left (long width) 32) (bit-and (long height) 0xFFFFFFFF))
            packed-fr (bit-or (bit-shift-left (long fps) 32) 1)

            pp-omt   (.allocate tmp w/C_PTR)
            _        (w/check-hr! (int (.invokeWithArguments create-mt (object-array [pp-omt]))) "MFCreateMediaType(hwOut)")
            out-mt   (.get pp-omt w/C_PTR 0)
            _        (do (attr-set-guid! out-mt (:mt-major guids-mf) (:major-video guids-mf))
                         (attr-set-guid! out-mt (:mt-subtype guids-mf) (:sub-h264 guids-mf))
                         (attr-set-u32!  out-mt (:mt-avg-bitrate guids) (long bitrate-bps))
                         (attr-set-u32!  out-mt (:mt-interlace guids) 2)
                         (attr-set-u64!  out-mt (:mt-frame-sz guids-mf) packed-sz)
                         (attr-set-u64!  out-mt (:mt-frame-rate guids) packed-fr)
                         (attr-set-u32!  out-mt (:mt-profile guids) 77)
                         (w/check-hr! (int (.invokeWithArguments f-set-out (object-array [mft (int 0) out-mt (int 0)]))) "HW SetOutputType(H264)")
                         (w/com-release! out-mt))

            pp-imt   (.allocate tmp w/C_PTR)
            _        (w/check-hr! (int (.invokeWithArguments create-mt (object-array [pp-imt]))) "MFCreateMediaType(hwIn)")
            in-mt    (.get pp-imt w/C_PTR 0)
            _        (do (attr-set-guid! in-mt (:mt-major guids-mf) (:major-video guids-mf))
                         (attr-set-guid! in-mt (:mt-subtype guids-mf) (:sub-nv12 guids-mf))
                         (attr-set-u32!  in-mt (:mt-interlace guids) 2)
                         (attr-set-u64!  in-mt (:mt-frame-sz guids-mf) packed-sz)
                         (attr-set-u64!  in-mt (:mt-frame-rate guids) packed-fr)
                         (w/check-hr! (int (.invokeWithArguments f-set-in (object-array [mft (int 0) in-mt (int 0)]))) "HW SetInputType(NV12)")
                         (w/com-release! in-mt))

            ;; 6. Query IMFMediaEventGenerator (for Async MFT) & ICodecAPI (for live bitrate / Force-IDR)
            ^MethodHandle f-qi (w/vtable-fn mft 0 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
            pp-ev    (.allocate tmp w/C_PTR)
            ev-gen   (when (and async? (zero? (int (.invokeWithArguments f-qi (object-array [mft (:iid-event-gen guids) pp-ev])))))
                       (.get pp-ev w/C_PTR 0))
            pp-capi  (.allocate tmp w/C_PTR)
            codec-api (when (zero? (int (.invokeWithArguments f-qi (object-array [mft (:iid-codec-api guids) pp-capi]))))
                        (.get pp-capi w/C_PTR 0))
            f-set-val (when codec-api
                        (w/vtable-fn codec-api 9 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR]))))

            ;; Output stream info (vtable index 7)
            osi      (.allocate tmp 16 4)
            ^MethodHandle f-osi (w/vtable-fn mft 7 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR])))
            _        (.invokeWithArguments f-osi (object-array [mft (int 0) osi]))
            flags    (.get osi w/C_INT 0)
            cb-size  (max 262144 (.get osi w/C_INT 4))]
        (when codec-api
          (codec-set-ui4! {:codec-api codec-api :f-set-val f-set-val} (:api-gop-size guids) (long fps)))
        (.invokeWithArguments f-msg (object-array [mft (int mft-msg-begin-streaming) (long 0)]))
        (.invokeWithArguments f-msg (object-array [mft (int mft-msg-start-of-stream) (long 0)]))
        {:mf           mf-ctx
         :dxgi-mgr     dxgi-mgr
         :mft          mft
         :async?       async?
         :ev-gen       ev-gen
         :f-get-ev     (when ev-gen (w/vtable-fn ev-gen 3 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR]))))
         :codec-api    codec-api
         :f-set-val    f-set-val
         :api-mean-br  (:api-mean-br guids)
         :api-force-kf (:api-force-kf guids)
         :iid-tex2d    (:iid-tex2d guids)
         :f-dxgi-buf   f-dxgi-buf
         :fps          (long fps)
         :flags        flags
         :cb-size      cb-size
         :f-in         (w/vtable-fn mft 24 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT])))
         :f-out        (w/vtable-fn mft 25 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT w/C_PTR w/C_PTR])))}))))

(defn- pull-one-output!
  [{:keys [mf mft flags cb-size ^MethodHandle f-out]} ^Arena tmp]
  (let [out-buf   (.allocate tmp 32 8)
        p-status  (.allocate tmp w/C_INT)
        provides? (not= 0 (bit-and (long flags) 0x300))
        {:keys [^MethodHandle create-sample ^MethodHandle create-buf]} mf
        ^MemorySegment out-sample
        (if provides?
          MemorySegment/NULL
          (let [pp-s (.allocate tmp w/C_PTR)
                pp-b (.allocate tmp w/C_PTR)
                _    (w/check-hr! (int (.invokeWithArguments create-sample (object-array [pp-s]))) "MFCreateSample(hwOut)")
                s    (.get pp-s w/C_PTR 0)
                _    (w/check-hr! (int (.invokeWithArguments create-buf (object-array [(int cb-size) pp-b]))) "MFCreateMemoryBuffer(hwOut)")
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
      (if (zero? hr)
        (let [res-sample (.get out-buf w/C_PTR 8)
              pp-b       (.allocate tmp w/C_PTR)
              ^MethodHandle f-contig (w/vtable-fn res-sample 41 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
              _          (w/check-hr! (int (.invokeWithArguments f-contig (object-array [res-sample pp-b]))) "HW ConvertToContiguous")
              buf        (.get pp-b w/C_PTR 0)
              pp-ptr     (.allocate tmp w/C_PTR)
              p-len      (.allocate tmp w/C_INT)
              ^MethodHandle f-lock   (w/vtable-fn buf 3 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
              ^MethodHandle f-unlock (w/vtable-fn buf 4 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))]
          (w/check-hr! (int (.invokeWithArguments f-lock (object-array [buf pp-ptr MemorySegment/NULL p-len]))) "HW Lock")
          (let [n   (.get p-len w/C_INT 0)
                src (.reinterpret (.get pp-ptr w/C_PTR 0) n)
                out (byte-array n)]
            (when (pos? n) (MemorySegment/copy src w/C_BYTE 0 out 0 n))
            (.invokeWithArguments f-unlock (object-array [buf]))
            (w/com-release! buf)
            (w/com-release! res-sample)
            out))
        (do
          (when-not provides? (w/com-release! out-sample))
          nil)))))

(defn encode-gpu-texture!
  "Zero-Copy GPU encode: wraps VRAM ID3D11Texture2D(NV12) directly via MFCreateDXGISurfaceBuffer
   and feeds it to the Hardware H.264 MFT (NVENC/QSV/AMF). Returns vector of Annex-B byte[]s."
  [{:keys [mf mft async? ev-gen ^MethodHandle f-get-ev ^MethodHandle f-dxgi-buf
           iid-tex2d fps ^MethodHandle f-in] :as encoder}
   ^MemorySegment nv12-tex ts-ms]
  (with-open [tmp (Arena/ofConfined)]
    (let [{:keys [^MethodHandle create-sample]} mf
          dur-ms (quot 1000 (max 1 (long fps)))
          pp-s   (.allocate tmp w/C_PTR)
          pp-b   (.allocate tmp w/C_PTR)
          _      (w/check-hr! (int (.invokeWithArguments create-sample (object-array [pp-s]))) "MFCreateSample(zeroCopy)")
          sample (.get pp-s w/C_PTR 0)
          ;; Zero-Copy VRAM wrap: MFCreateDXGISurfaceBuffer(IID_ID3D11Texture2D, nv12-tex, 0, FALSE, &buf)
          _      (w/check-hr! (int (.invokeWithArguments f-dxgi-buf (object-array [iid-tex2d nv12-tex (int 0) (int 0) pp-b])))
                              "MFCreateDXGISurfaceBuffer")
          buf    (.get pp-b w/C_PTR 0)
          ^MethodHandle f-add (w/vtable-fn sample 42 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
          ^MethodHandle f-st  (w/vtable-fn sample 36 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG])))
          ^MethodHandle f-sd  (w/vtable-fn sample 38 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG])))]
      (.invokeWithArguments f-add (object-array [sample buf]))
      (.invokeWithArguments f-st  (object-array [sample (* (long ts-ms) 10000)]))
      (.invokeWithArguments f-sd  (object-array [sample (* (long dur-ms) 10000)]))
      (w/com-release! buf)
      (try
        (if-not async?
          (do
            (.invokeWithArguments f-in (object-array [mft (int 0) sample (int 0)]))
            (loop [pkts []]
              (if-let [p (pull-one-output! encoder tmp)]
                (recur (conj pkts p))
                pkts)))
          ;; Async Hardware MFT (NVENC): pump METransformNeedInput / METransformHaveOutput events!
          (let [pp-ev   (.allocate tmp w/C_PTR)
                p-etype (.allocate tmp w/C_INT)]
            (loop [fed? false pkts [] guard 0]
              (if (> guard 24)
                pkts
                (let [flags (if fed? 1 0) ;; block until NeedInput, then non-blocking drain HaveOutput
                      hr    (int (.invokeWithArguments f-get-ev (object-array [ev-gen (int flags) pp-ev])))]
                  (if (zero? hr)
                    (let [ev (.get pp-ev w/C_PTR 0)
                          ^MethodHandle f-gt (w/vtable-fn ev 33 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))]
                      (.invokeWithArguments f-gt (object-array [ev p-etype]))
                      (let [et (.get p-etype w/C_INT 0)]
                        (w/com-release! ev)
                        (cond
                          (and (= et me-transform-need-input) (not fed?))
                          (do
                            (.invokeWithArguments f-in (object-array [mft (int 0) sample (int 0)]))
                            (recur true pkts (inc guard)))

                          (= et me-transform-have-output)
                          (if-let [p (pull-one-output! encoder tmp)]
                            (recur fed? (conj pkts p) (inc guard))
                            (recur fed? pkts (inc guard)))

                          :else
                          (recur fed? pkts (inc guard)))))
                    pkts))))))
        (finally
          (w/com-release! sample))))))

(defn destroy-hw-h264-encoder!
  [{:keys [codec-api ev-gen mft dxgi-mgr]}]
  (doseq [obj [codec-api ev-gen mft dxgi-mgr]]
    (when obj (w/com-release! obj))))
