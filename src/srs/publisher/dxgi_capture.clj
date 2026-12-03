(ns srs.publisher.dxgi-capture
  "Pure Clojure + Java 21 FFM GPU-to-GPU Zero-Copy Desktop Capture & Color Conversion.
   Pipeline (100% in GPU VRAM, 0 CPU pixel copies!):
     1. D3D11CreateDevice (Hardware GPU + BGRA_SUPPORT + MultithreadProtected)
     2. DXGI Desktop Duplication (IDXGIOutput1::DuplicateOutput -> ID3D11Texture2D BGRA in VRAM)
     3. D3D11 VideoProcessor (ID3D11VideoContext::VideoProcessorBlt -> GPU Scale + BGRA->NV12 in VRAM)
   Output is a VRAM ID3D11Texture2D (DXGI_FORMAT_NV12) passed directly to MFCreateDXGISurfaceBuffer!"
  (:require [srs.player.win32 :as w])
  (:import [java.lang.foreign Arena FunctionDescriptor MemoryLayout MemorySegment SymbolLookup]
           [java.lang.invoke MethodHandle]))

(set! *warn-on-reflection* true)

(def ^:const d3d-driver-type-hardware 1)
(def ^:const d3d11-create-device-bgra-support 0x20)
(def ^:const d3d11-sdk-version 7)
(def ^:const dxgi-format-b8g8r8a8-unorm 87)
(def ^:const dxgi-format-nv12 103)
(def ^:const d3d11-bind-render-target 0x20)
(def ^:const d3d11-bind-shader-resource 0x08)
(def ^:const dxgi-error-wait-timeout (unchecked-int 0x887A0027))
(def ^:const dxgi-error-access-lost  (unchecked-int 0x887A0026))

(defn- alloc-dxgi-guids [^Arena arena]
  {:iid-multithread   (w/alloc-guid arena 0x9b7e4e00 0x342c 0x4106 [0xa1 0x9f 0x4f 0x27 0x04 0xf6 0x89 0xf0])
   :iid-dxgi-device   (w/alloc-guid arena 0x54ec77fa 0x1377 0x44e6 [0x8c 0x32 0x88 0xfd 0x5f 0x44 0xc8 0x4c])
   :iid-dxgi-output1  (w/alloc-guid arena 0x00cddea8 0x939b 0x4b83 [0xa3 0x40 0xa6 0x85 0x22 0x66 0x66 0xcc])
   :iid-tex2d         (w/alloc-guid arena 0x6f15aaf2 0xd208 0x4e89 [0x9a 0xb4 0x48 0x95 0x35 0xd3 0x4f 0x9c])
   :iid-video-device  (w/alloc-guid arena 0x10ec4d5b 0x975a 0x4689 [0xb9 0xe4 0xd0 0xaa 0xc3 0x0f 0xe3 0x33])
   :iid-video-context (w/alloc-guid arena 0x61f21c45 0x3c0e 0x4a74 [0x9c 0xea 0x67 0x10 0x0d 0x9a 0xd5 0xe4])})

(defn- qi
  ^MemorySegment [^Arena tmp ^MemorySegment obj ^MemorySegment iid]
  (let [pp-out (.allocate tmp w/C_PTR)
        ^MethodHandle f-qi (w/vtable-fn obj 0 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        hr (int (.invokeWithArguments f-qi (object-array [obj iid pp-out])))]
    (when (zero? hr)
      (.get pp-out w/C_PTR 0))))

(defn create-d3d11-texture2d!
  "Create a GPU VRAM ID3D11Texture2D with the given dimensions, DXGI format, and bind flags."
  ^MemorySegment [^MemorySegment device w h dxgi-fmt bind-flags]
  (with-open [tmp (Arena/ofConfined)]
    (let [desc   (.allocate tmp 44 4)
          pp-tex (.allocate tmp w/C_PTR)
          ^MethodHandle f-create (w/vtable-fn device 5 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))]
      (.set desc w/C_INT 0  (int w))          ;; Width
      (.set desc w/C_INT 4  (int h))          ;; Height
      (.set desc w/C_INT 8  (int 1))          ;; MipLevels
      (.set desc w/C_INT 12 (int 1))          ;; ArraySize
      (.set desc w/C_INT 16 (int dxgi-fmt))   ;; Format
      (.set desc w/C_INT 20 (int 1))          ;; SampleDesc.Count
      (.set desc w/C_INT 24 (int 0))          ;; SampleDesc.Quality
      (.set desc w/C_INT 28 (int 0))          ;; Usage = D3D11_USAGE_DEFAULT (VRAM)
      (.set desc w/C_INT 32 (int bind-flags)) ;; BindFlags
      (.set desc w/C_INT 36 (int 0))          ;; CPUAccessFlags = 0 (Pure GPU!)
      (.set desc w/C_INT 40 (int 0))          ;; MiscFlags
      (w/check-hr! (int (.invokeWithArguments f-create (object-array [device desc MemorySegment/NULL pp-tex])))
                   "ID3D11Device::CreateTexture2D")
      (.get pp-tex w/C_PTR 0))))

(defn create-gpu-pipeline!
  "Initialize D3D11 Hardware Device + Multithread protection + D3D11 VideoProcessor (GPU BGRA->NV12 + Scale)
   + optional DXGI Desktop Duplication (set :enable-dupl? false for offscreen/headless VRAM testing)."
  [^Arena arena {:keys [src-w src-h out-w out-h fps enable-dupl?]
                 :or   {src-w 1920 src-h 1080 out-w 1280 out-h 720 fps 30 enable-dupl? true}}]
  (let [d3d11-lib (SymbolLookup/libraryLookup "d3d11.dll" arena)
        guids     (alloc-dxgi-guids arena)
        f-create  (w/lookup-fn d3d11-lib "D3D11CreateDevice"
                              (FunctionDescriptor/of w/C_INT
                                                     (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT
                                                                               w/C_PTR w/C_INT w/C_INT
                                                                               w/C_PTR w/C_PTR w/C_PTR])))]
    (with-open [tmp (Arena/ofConfined)]
      (let [pp-dev (.allocate tmp w/C_PTR)
            pp-ctx (.allocate tmp w/C_PTR)
            _      (w/check-hr! (int (.invokeWithArguments
                                      f-create
                                      (object-array [MemorySegment/NULL (int d3d-driver-type-hardware)
                                                     MemorySegment/NULL (int d3d11-create-device-bgra-support)
                                                     MemorySegment/NULL (int 0) (int d3d11-sdk-version)
                                                     pp-dev MemorySegment/NULL pp-ctx])))
                                "D3D11CreateDevice")
            device (.get pp-dev w/C_PTR 0)
            ctx    (.get pp-ctx w/C_PTR 0)]
        ;; Enable D3D11 Multithread protection (required when sharing device with Media Foundation MFT!)
        (when-let [mt (qi tmp device (:iid-multithread guids))]
          (let [^MethodHandle f-setmt (w/vtable-fn mt 5 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT])))]
            (.invokeWithArguments f-setmt (object-array [mt (int 1)]))
            (w/com-release! mt)))

        ;; Optional DXGI Desktop Duplication
        (let [[dupl actual-src-w actual-src-h]
              (if enable-dupl?
                (try
                  (let [dxgi-dev  (qi tmp device (:iid-dxgi-device guids))
                        pp-adap   (.allocate tmp w/C_PTR)
                        ^MethodHandle f-adap (w/vtable-fn dxgi-dev 7 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
                        _         (w/check-hr! (int (.invokeWithArguments f-adap (object-array [dxgi-dev pp-adap]))) "GetAdapter")
                        adapter   (.get pp-adap w/C_PTR 0)
                        pp-out    (.allocate tmp w/C_PTR)
                        ^MethodHandle f-enum (w/vtable-fn adapter 7 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR])))
                        _         (w/check-hr! (int (.invokeWithArguments f-enum (object-array [adapter (int 0) pp-out]))) "EnumOutputs")
                        output    (.get pp-out w/C_PTR 0)
                        output1   (qi tmp output (:iid-dxgi-output1 guids))
                        pp-dupl   (.allocate tmp w/C_PTR)
                        ^MethodHandle f-dupl (w/vtable-fn output1 22 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
                        hr-dupl   (int (.invokeWithArguments f-dupl (object-array [output1 device pp-dupl])))
                        dupl-obj  (when (zero? hr-dupl) (.get pp-dupl w/C_PTR 0))
                        [dw dh]   (if dupl-obj
                                    (let [ddesc (.allocate tmp 36 4)
                                          ^MethodHandle f-gdesc (w/vtable-fn dupl-obj 7 (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_PTR])))]
                                      (.invokeWithArguments f-gdesc (object-array [dupl-obj ddesc]))
                                      [(.get ddesc w/C_INT 0) (.get ddesc w/C_INT 4)])
                                    [src-w src-h])]
                    (w/com-release! output1)
                    (w/com-release! output)
                    (w/com-release! adapter)
                    (w/com-release! dxgi-dev)
                    [dupl-obj dw dh])
                  (catch Exception _ [nil src-w src-h]))
                [nil src-w src-h])

              ;; D3D11 VideoDevice & VideoContext for GPU BGRA -> NV12 + Scale
              vid-dev  (qi tmp device (:iid-video-device guids))
              vid-ctx  (qi tmp ctx (:iid-video-context guids))
              _        (when-not (and vid-dev vid-ctx)
                         (throw (ex-info "GPU does not support ID3D11VideoDevice/VideoContext" {})))

              ;; VideoProcessorEnumerator + VideoProcessor
              cdesc    (.allocate tmp 44 4)
              _        (do (.set cdesc w/C_INT 0  (int 0))            ;; Progressive
                           (.set cdesc w/C_INT 4  (int fps))
                           (.set cdesc w/C_INT 8  (int 1))
                           (.set cdesc w/C_INT 12 (int actual-src-w))
                           (.set cdesc w/C_INT 16 (int actual-src-h))
                           (.set cdesc w/C_INT 20 (int fps))
                           (.set cdesc w/C_INT 24 (int 1))
                           (.set cdesc w/C_INT 28 (int out-w))
                           (.set cdesc w/C_INT 32 (int out-h))
                           (.set cdesc w/C_INT 36 (int 0)))           ;; Playback/realtime
              pp-enum  (.allocate tmp w/C_PTR)
              ^MethodHandle f-enum-vp (w/vtable-fn vid-dev 10 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
              _        (w/check-hr! (int (.invokeWithArguments f-enum-vp (object-array [vid-dev cdesc pp-enum]))) "CreateVideoProcessorEnumerator")
              vp-enum  (.get pp-enum w/C_PTR 0)

              pp-vp    (.allocate tmp w/C_PTR)
              ^MethodHandle f-mk-vp (w/vtable-fn vid-dev 4 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_INT w/C_PTR])))
              _        (w/check-hr! (int (.invokeWithArguments f-mk-vp (object-array [vid-dev vp-enum (int 0) pp-vp]))) "CreateVideoProcessor")
              vp       (.get pp-vp w/C_PTR 0)

              ;; Allocate persistent VRAM BGRA staging texture & VRAM NV12 output texture (zero per-frame alloc!)
              bgra-tex (create-d3d11-texture2d! device actual-src-w actual-src-h dxgi-format-b8g8r8a8-unorm
                                                (bit-or d3d11-bind-render-target d3d11-bind-shader-resource))
              nv12-tex (create-d3d11-texture2d! device out-w out-h dxgi-format-nv12 d3d11-bind-render-target)

              ;; Input View (BGRA VRAM texture) & Output View (NV12 VRAM texture)
              iv-desc  (.allocate tmp 16 4)
              _        (do (.set iv-desc w/C_INT 0 (int 0)) (.set iv-desc w/C_INT 4 (int 1))
                           (.set iv-desc w/C_INT 8 (int 0)) (.set iv-desc w/C_INT 12 (int 0)))
              pp-iv    (.allocate tmp w/C_PTR)
              ^MethodHandle f-iv (w/vtable-fn vid-dev 8 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
              _        (w/check-hr! (int (.invokeWithArguments f-iv (object-array [vid-dev bgra-tex vp-enum iv-desc pp-iv]))) "CreateVideoProcessorInputView")
              in-view  (.get pp-iv w/C_PTR 0)

              ov-desc  (.allocate tmp 12 4)
              _        (do (.set ov-desc w/C_INT 0 (int 1)) (.set ov-desc w/C_INT 4 (int 0)))
              pp-ov    (.allocate tmp w/C_PTR)
              ^MethodHandle f-ov (w/vtable-fn vid-dev 9 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
              _        (w/check-hr! (int (.invokeWithArguments f-ov (object-array [vid-dev nv12-tex vp-enum ov-desc pp-ov]))) "CreateVideoProcessorOutputView")
              out-view (.get pp-ov w/C_PTR 0)]
          {:device      device
           :ctx         ctx
           :dupl        dupl
           :vid-dev     vid-dev
           :vid-ctx     vid-ctx
           :vp-enum     vp-enum
           :vp          vp
           :bgra-tex    bgra-tex
           :nv12-tex    nv12-tex
           :in-view     in-view
           :out-view    out-view
           :guids       guids
           :src-w       actual-src-w
           :src-h       actual-src-h
           :out-w       out-w
           :out-h       out-h
           :f-copy      (w/vtable-fn ctx 47 (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
           :f-vp-blt    (w/vtable-fn vid-ctx 53 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_INT w/C_INT w/C_PTR])))})))))

(defn capture-gpu-nv12!
  "Acquire next desktop frame in VRAM (if DXGI duplication active) and run GPU VideoProcessorBlt
   (BGRA VRAM -> NV12 VRAM, 0 CPU pixel copies!). Returns the VRAM ID3D11Texture2D (:nv12-tex)."
  ^MemorySegment [{:keys [ctx dupl vid-ctx vp bgra-tex nv12-tex in-view out-view guids
                          ^MethodHandle f-copy ^MethodHandle f-vp-blt]} timeout-ms]
  (with-open [tmp (Arena/ofConfined)]
    ;; 1. Acquire desktop texture in VRAM & GPU-copy to bgra-tex
    (when dupl
      (let [frame-info (.allocate tmp 48 8)
            pp-res     (.allocate tmp w/C_PTR)
            ^MethodHandle f-acq (w/vtable-fn dupl 8 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_PTR])))
            ^MethodHandle f-rel (w/vtable-fn dupl 14 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
            hr         (int (.invokeWithArguments f-acq (object-array [dupl (int timeout-ms) frame-info pp-res])))]
        (when (zero? hr)
          (let [desk-res (.get pp-res w/C_PTR 0)]
            (try
              (when-let [desk-tex (qi tmp desk-res (:iid-tex2d guids))]
                (.invokeWithArguments f-copy (object-array [ctx bgra-tex desk-tex]))
                (w/com-release! desk-tex))
              (finally
                (w/com-release! desk-res)
                (.invokeWithArguments f-rel (object-array [dupl]))))))))
    ;; 2. GPU Hardware Scale + BGRA -> NV12 directly in VRAM! (D3D11_VIDEO_PROCESSOR_STREAM = 72 bytes on x64)
    (let [stream (.allocate tmp 72 8)]
      (.fill stream (byte 0))
      (.set stream w/C_INT 0  (int 1))                   ;; Enable = TRUE
      (.set stream w/C_PTR 32 ^MemorySegment in-view)    ;; pInputSurface = bgra-tex view
      (w/check-hr! (int (.invokeWithArguments f-vp-blt (object-array [vid-ctx vp out-view (int 0) (int 1) stream])))
                   "ID3D11VideoContext::VideoProcessorBlt"))
    nv12-tex))

(defn destroy-gpu-pipeline!
  [{:keys [dupl out-view in-view nv12-tex bgra-tex vp vp-enum vid-ctx vid-dev ctx device]}]
  (doseq [obj [dupl out-view in-view nv12-tex bgra-tex vp vp-enum vid-ctx vid-dev ctx device]]
    (when obj (w/com-release! obj))))
