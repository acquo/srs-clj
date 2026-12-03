(ns srs.publisher.nvenc
  "100% Pure Clojure + Java 21 FFM Direct NVIDIA NVENC (nvEncodeAPI64.dll) GPU-to-GPU Zero-Copy H.264 Encoder.
   Bypasses Media Foundation completely:
     DXGI Desktop Duplication (VRAM) -> D3D11 VideoProcessor (VRAM NV12)
       -> nvEncRegisterResource(ID3D11Texture2D) -> nvEncMapInputResource
       -> nvEncEncodePicture (P4 + ULTRA_LOW_LATENCY, 0 B-frames, sub-2ms!)
       -> nvEncLockBitstream (only compressed H.264 Annex-B bytes cross PCIe!)
   Supports live DBR bitrate changes via nvEncReconfigureEncoder and instant Force-IDR!"
  (:require [srs.player.win32 :as w])
  (:import [java.lang.foreign Arena FunctionDescriptor MemoryLayout MemorySegment SymbolLookup]
           [java.lang.invoke MethodHandle]))

(set! *warn-on-reflection* true)

;; NVENC 12.1 ABI Version Constants (compiler-verified against nvEncodeAPI.h n12.1.14.0)
(def ^:const nvenc-api-version               0x0100000C)
(def ^:const ver-func-list                   0x7102000C)
(def ^:const ver-open-session-ex             0x7101000C)
(def ^:const ver-preset-config               (unchecked-int 0xF104000C))
(def ^:const ver-config                      (unchecked-int 0xF108000C))
(def ^:const ver-init-params                 (unchecked-int 0xF106000C))
(def ^:const ver-create-bitstream            0x7101000C)
(def ^:const ver-register-resource           0x7104000C)
(def ^:const ver-map-input-resource          0x7104000C)
(def ^:const ver-pic-params                  (unchecked-int 0xF106000C))
(def ^:const ver-lock-bitstream              (unchecked-int 0xF101000C))
(def ^:const ver-reconfigure-params          (unchecked-int 0xF101000C))

(def ^:const nv-enc-device-type-directx      0)
(def ^:const nv-enc-tuning-ultra-low-latency 3)
(def ^:const nv-enc-rc-cbr                   2)
(def ^:const nv-enc-res-type-directx         0)
(def ^:const nv-enc-fmt-nv12                 1)
(def ^:const nv-enc-input-image              0)
(def ^:const nv-enc-pic-struct-frame         1)
(def ^:const nv-enc-pic-flag-forceidr        0x02)
(def ^:const nv-enc-pic-flag-output-spspps   0x04)

(defn- check-nv!
  ([^long st ^String label]
   (check-nv! st label nil nil))
  ([^long st ^String label ^MethodHandle f-last-err ^MemorySegment h-enc]
   (when-not (zero? st)
     (let [detail (when (and f-last-err h-enc)
                    (try
                      (let [^MemorySegment p (.invokeWithArguments f-last-err (object-array [h-enc]))]
                        (when (and p (not (zero? (.address p))))
                          (.getUtf8String (.reinterpret p 512) 0)))
                      (catch Exception _ nil)))]
       (throw (ex-info (format "NVENC %s failed with NVENCSTATUS=%d%s"
                               label st (if detail (str " (" detail ")") ""))
                       {:nvenc-status st :label label :detail detail}))))))

(defn- fn-at ^MethodHandle [^MemorySegment flist ^long byte-off ^FunctionDescriptor desc]
  (w/downcall (.get flist w/C_PTR byte-off) desc))

(defn create-nvenc-encoder!
  "Open a DirectX11 zero-copy NVENC H.264 Ultra-Low-Latency session on `d3d11-device`
   and pre-register the persistent VRAM NV12 `ID3D11Texture2D` (`nv12-tex`)."
  [^Arena arena ^MemorySegment d3d11-device ^MemorySegment nv12-tex width height fps bitrate-bps]
  (let [nv-lib    (SymbolLookup/libraryLookup "nvEncodeAPI64.dll" arena)
        f-create  (w/lookup-fn nv-lib "NvEncodeAPICreateInstance"
                               (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        flist     (.allocate arena 2552 8)
        _         (.fill flist (byte 0))
        _         (.set flist w/C_INT 0 (int ver-func-list))
        _         (check-nv! (int (.invokeWithArguments f-create (object-array [flist]))) "NvEncodeAPICreateInstance")

        ;; Resolve NVENC function pointers from NV_ENCODE_API_FUNCTION_LIST (exact MSVC x64 offsets)
        ^MethodHandle f-open     (fn-at flist 240 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-preset   (fn-at flist 320 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_INT w/C_PTR])))
        ^MethodHandle f-init     (fn-at flist 96  (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-reconf   (fn-at flist 264 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-mk-bs    (fn-at flist 120 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-rm-bs    (fn-at flist 128 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-reg      (fn-at flist 248 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-unreg    (fn-at flist 256 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-map      (fn-at flist 208 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-unmap    (fn-at flist 216 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-encode   (fn-at flist 136 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-lock     (fn-at flist 144 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-unlock   (fn-at flist 152 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        ^MethodHandle f-destroy  (fn-at flist 224 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        ^MethodHandle f-last-err (fn-at flist 304 (FunctionDescriptor/of w/C_PTR (into-array MemoryLayout [w/C_PTR])))

        guid-h264 (w/alloc-guid arena 0x6bc82762 0x4e63 0x4ca4 [0xaa 0x85 0x1e 0x50 0xf3 0x21 0xf6 0xbf])
        guid-p4   (w/alloc-guid arena 0x90a7b826 0xdf06 0x4862 [0xb9 0xd2 0xcd 0x6d 0x73 0xa0 0x86 0x81])

        ;; Persistent structs in arena (reused for live nvEncReconfigureEncoder!)
        enc-cfg   (.allocate arena 3584 8)
        init-p    (.allocate arena 1808 8)]
    (with-open [tmp (Arena/ofConfined)]
      ;; 1. Open DirectX11 NVENC Encode Session
      (let [open-p (.allocate tmp 1552 8)
            pp-enc (.allocate tmp w/C_PTR)]
        (.fill open-p (byte 0))
        (.set open-p w/C_INT 0  (int ver-open-session-ex))
        (.set open-p w/C_INT 4  (int nv-enc-device-type-directx))
        (.set open-p w/C_PTR 8  d3d11-device)
        (.set open-p w/C_INT 24 (int nvenc-api-version))
        (check-nv! (int (.invokeWithArguments f-open (object-array [open-p pp-enc]))) "nvEncOpenEncodeSessionEx")
        (let [h-enc (.get pp-enc w/C_PTR 0)
              ;; 2. Fetch P4 + ULTRA_LOW_LATENCY preset config
              preset-p (.allocate tmp 5128 8)]
          (.fill preset-p (byte 0))
          (.set preset-p w/C_INT 0 (int ver-preset-config))
          (.set preset-p w/C_INT 8 (int ver-config)) ;; presetCfg.version
          (check-nv! (int (.invokeWithArguments f-preset
                                                (object-array [h-enc guid-h264 guid-p4
                                                               (int nv-enc-tuning-ultra-low-latency) preset-p])))
                     "nvEncGetEncodePresetConfigEx")
          ;; Copy presetCfg (offset 8, 3584 bytes) into persistent enc-cfg
          (MemorySegment/copy preset-p 8 enc-cfg 0 3584)
          (.set enc-cfg w/C_INT 0   (int ver-config))
          (.set enc-cfg w/C_INT 20  (int fps))             ;; gopLength = 1s GOP
          (.set enc-cfg w/C_INT 24  (int 1))               ;; frameIntervalP = 1 (0 B-frames!)
          (.set enc-cfg w/C_INT 44  (int nv-enc-rc-cbr))   ;; CBR
          (.set enc-cfg w/C_INT 60  (int bitrate-bps))     ;; averageBitRate
          (.set enc-cfg w/C_INT 64  (int bitrate-bps))     ;; maxBitRate
          (.set enc-cfg w/C_INT 68  (int bitrate-bps))     ;; vbvBufferSize (1s)
          (.set enc-cfg w/C_INT 72  (int bitrate-bps))     ;; vbvInitialDelay
          (.set enc-cfg w/C_INT 176 (int fps))             ;; h264Config.idrPeriod = 1s

          ;; 3. Initialize NVENC Encoder
          (.fill init-p (byte 0))
          (.set init-p w/C_INT 0   (int ver-init-params))
          (MemorySegment/copy guid-h264 0 init-p 4 16)
          (MemorySegment/copy guid-p4   0 init-p 20 16)
          (.set init-p w/C_INT 36  (int width))
          (.set init-p w/C_INT 40  (int height))
          (.set init-p w/C_INT 44  (int width))
          (.set init-p w/C_INT 48  (int height))
          (.set init-p w/C_INT 52  (int fps))
          (.set init-p w/C_INT 56  (int 1))
          (.set init-p w/C_INT 64  (int 1))                ;; enablePTD = 1
          (.set init-p w/C_PTR 88  enc-cfg)
          (.set init-p w/C_INT 96  (int width))
          (.set init-p w/C_INT 100 (int height))
          (.set init-p w/C_INT 136 (int nv-enc-tuning-ultra-low-latency))
          (check-nv! (int (.invokeWithArguments f-init (object-array [h-enc init-p]))) "nvEncInitializeEncoder")

          ;; 4. Create Output Bitstream Buffer
          (let [bs-p (.allocate tmp 776 8)]
            (.fill bs-p (byte 0))
            (.set bs-p w/C_INT 0 (int ver-create-bitstream))
            (check-nv! (int (.invokeWithArguments f-mk-bs (object-array [h-enc bs-p]))) "nvEncCreateBitstreamBuffer")
            (let [h-bs (.get bs-p w/C_PTR 16)
                  ;; 5. Register VRAM NV12 ID3D11Texture2D ONCE (Zero-Copy!)
                  reg-p (.allocate tmp 1536 8)]
              (.fill reg-p (byte 0))
              (.set reg-p w/C_INT 0  (int ver-register-resource))
              (.set reg-p w/C_INT 4  (int nv-enc-res-type-directx))
              (.set reg-p w/C_INT 8  (int width))
              (.set reg-p w/C_INT 12 (int height))
              (.set reg-p w/C_INT 16 (int 0))
              (.set reg-p w/C_PTR 24 nv12-tex)
              (.set reg-p w/C_INT 40 (int nv-enc-fmt-nv12))
              (.set reg-p w/C_INT 44 (int nv-enc-input-image))
              (check-nv! (int (.invokeWithArguments f-reg (object-array [h-enc reg-p]))) "nvEncRegisterResource")
              (let [h-reg (.get reg-p w/C_PTR 32)]
                {:backend        :nvenc
                 :h-enc          h-enc
                 :h-bs           h-bs
                 :h-reg          h-reg
                 :enc-cfg        enc-cfg
                 :init-p         init-p
                 :width          (int width)
                 :height         (int height)
                 :fps            (int fps)
                 :frame-idx      (atom 0)
                 :force-idr?     (atom true)
                 :lock           (Object.)
                 :f-reconf       f-reconf
                 :f-rm-bs        f-rm-bs
                 :f-unreg        f-unreg
                 :f-map          f-map
                 :f-unmap        f-unmap
                 :f-encode       f-encode
                 :f-lock         f-lock
                 :f-unlock       f-unlock
                 :f-destroy      f-destroy
                 :f-last-err     f-last-err}))))))))

(defn set-bitrate!
  "Live NVENC CBR bitrate update via nvEncReconfigureEncoder (zero frame drop, instant effect)."
  [{:keys [h-enc ^MemorySegment enc-cfg ^MemorySegment init-p lock ^MethodHandle f-reconf]} new-bps]
  (locking lock
    (with-open [tmp (Arena/ofConfined)]
      (let [b      (int (long new-bps))
            reconf (.allocate tmp 1824 8)]
        (.set enc-cfg w/C_INT 60 b)
        (.set enc-cfg w/C_INT 64 b)
        (.set enc-cfg w/C_INT 68 b)
        (.set enc-cfg w/C_INT 72 b)
        (.fill reconf (byte 0))
        (.set reconf w/C_INT 0 (int ver-reconfigure-params))
        (MemorySegment/copy init-p 0 reconf 8 1808)
        (zero? (int (.invokeWithArguments f-reconf (object-array [h-enc reconf]))))))))

(defn force-keyframe!
  "Schedule an immediate IDR + SPS/PPS on the very next encoded NVENC frame."
  [{:keys [force-idr?]}]
  (reset! force-idr? true)
  true)

(defn encode-registered-frame!
  "Zero-Copy NVENC encode of the registered VRAM NV12 ID3D11Texture2D.
   Returns a vector containing the encoded H.264 Annex-B byte[] access unit."
  [{:keys [^MemorySegment h-enc ^MemorySegment h-bs ^MemorySegment h-reg width height frame-idx force-idr? lock
           ^MethodHandle f-map ^MethodHandle f-unmap ^MethodHandle f-encode
           ^MethodHandle f-lock ^MethodHandle f-unlock ^MethodHandle f-last-err]} ts-ms]
  (locking lock
    (with-open [tmp (Arena/ofConfined)]
      (let [map-p (.allocate tmp 1544 8)]
        (.fill map-p (byte 0))
        (.set map-p w/C_INT 0  (int ver-map-input-resource))
        (.set map-p w/C_PTR 16 h-reg)
        (check-nv! (int (.invokeWithArguments f-map (object-array [h-enc map-p]))) "nvEncMapInputResource")
        (let [mapped-res (.get map-p w/C_PTR 24)
              mapped-fmt (.get map-p w/C_INT 32)]
          (try
            (let [pic-p  (.allocate tmp 3360 8)
                  fidx   (int (swap! frame-idx inc))
                  idr?   (compare-and-set! force-idr? true false)
                  flags  (if idr? (bit-or nv-enc-pic-flag-forceidr nv-enc-pic-flag-output-spspps) 0)]
              (.fill pic-p (byte 0))
              (.set pic-p w/C_INT 0  (int ver-pic-params))
              (.set pic-p w/C_INT 4  (int width))
              (.set pic-p w/C_INT 8  (int height))
              (.set pic-p w/C_INT 12 (int 0))
              (.set pic-p w/C_INT 16 (int flags))
              (.set pic-p w/C_INT 20 fidx)
              (.set pic-p w/C_LONG 24 (long ts-ms))
              (.set pic-p w/C_PTR 40 mapped-res)
              (.set pic-p w/C_PTR 48 h-bs)
              (.set pic-p w/C_INT 64 mapped-fmt)
              (.set pic-p w/C_INT 68 (int nv-enc-pic-struct-frame))
              (check-nv! (int (.invokeWithArguments f-encode (object-array [h-enc pic-p]))) "nvEncEncodePicture")
              ;; Lock bitstream & copy only the small compressed H.264 Annex-B bytes!
              (let [lk-p (.allocate tmp 1552 8)]
                (.fill lk-p (byte 0))
                (.set lk-p w/C_INT 0 (int ver-lock-bitstream))
                (.set lk-p w/C_PTR 8 h-bs)
                (check-nv! (int (.invokeWithArguments f-lock (object-array [h-enc lk-p]))) "nvEncLockBitstream" f-last-err h-enc)
                (try
                  (let [sz  (.get lk-p w/C_INT 36)
                        ptr (.reinterpret (.get lk-p w/C_PTR 56) sz)
                        out (byte-array sz)]
                    (when (pos? sz)
                      (MemorySegment/copy ptr w/C_BYTE 0 out 0 sz))
                    (if (pos? sz) [out] []))
                  (finally
                    (.invokeWithArguments f-unlock (object-array [h-enc h-bs]))))))
            (finally
              (.invokeWithArguments f-unmap (object-array [h-enc mapped-res])))))))))

(defn destroy-nvenc-encoder!
  [{:keys [h-enc h-bs h-reg ^MethodHandle f-unreg ^MethodHandle f-rm-bs ^MethodHandle f-destroy]}]
  (try (.invokeWithArguments f-unreg (object-array [h-enc h-reg])) (catch Exception _ nil))
  (try (.invokeWithArguments f-rm-bs (object-array [h-enc h-bs])) (catch Exception _ nil))
  (try (.invokeWithArguments f-destroy (object-array [h-enc])) (catch Exception _ nil)))
