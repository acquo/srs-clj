(ns srs.player.d3d12
  "Pure Clojure Direct3D 12 GPU renderer via Java 21 Foreign Function & Memory API.
   Uploads RGBA video frames into a 256-byte aligned D3D12 UPLOAD heap buffer and
   blits directly to an IDXGISwapChain3 Flip-Model backbuffer via CopyTextureRegion."
  (:require [srs.player.win32 :as w])
  (:import [java.lang.foreign Arena FunctionDescriptor MemoryLayout MemorySegment SymbolLookup]
           [java.lang.invoke MethodHandle]))

(set! *warn-on-reflection* true)

(def ^:const dxgi-format-r8g8b8a8-unorm 28)
(def ^:const d3d-feature-level-11-0     0xB000)
(def ^:const d3d12-resource-state-present      0x0)
(def ^:const d3d12-resource-state-copy-dest    0x400)
(def ^:const d3d12-resource-state-generic-read 0xAC3) ;; D3D12_RESOURCE_STATE_GENERIC_READ
(def ^:const d3d12-pitch-alignment      256)
(def ^:const buffer-count               2)

(defn align-256 ^long [^long n]
  (bit-and (+ n (dec d3d12-pitch-alignment))
           (bit-not (dec d3d12-pitch-alignment))))

(defn- alloc-iids
  [^Arena arena]
  {:device    (w/alloc-guid arena 0x189819f1 0x1db6 0x4b57 [0xbe 0x54 0x18 0x21 0x33 0x9b 0x85 0xf7])
   :factory4  (w/alloc-guid arena 0x1bc6ea02 0xef36 0x464f [0xbf 0x0c 0x21 0xca 0x39 0xe5 0x16 0x8a])
   :cmd-queue (w/alloc-guid arena 0x0ec870a6 0x5d7e 0x4c22 [0x8c 0xfc 0x5b 0xaa 0xe0 0x76 0x16 0xed])
   :swap3     (w/alloc-guid arena 0x94d99bdb 0xf1f8 0x4ab0 [0xb2 0x36 0x7d 0xa0 0x17 0x0e 0xda 0xb1])
   :resource  (w/alloc-guid arena 0x696442be 0xa72e 0x4059 [0xbc 0x79 0x5b 0x5c 0x98 0x04 0x0f 0xad])
   :cmd-alloc (w/alloc-guid arena 0x6102dee4 0xaf59 0x4b09 [0xb9 0x99 0xb4 0x4d 0x73 0xf0 0x9b 0x24])
   :cmd-list  (w/alloc-guid arena 0x5b160d0f 0xac1b 0x4185 [0x8b 0xa8 0xb3 0xae 0x42 0xa5 0xa4 0x55])
   :fence     (w/alloc-guid arena 0x0a753dcf 0xc4d8 0x4b91 [0xad 0xf6 0xbe 0x5a 0x60 0xd9 0x5a 0x76])})

(defn- out-ptr [^Arena arena]
  (.allocate arena w/C_PTR))

(defn- read-ptr ^MemorySegment [^MemorySegment pp]
  (.get pp w/C_PTR 0))

(defn create-renderer!
  "Initialize Direct3D 12 Device, CommandQueue, IDXGISwapChain3, CommandAllocator,
   GraphicsCommandList, Fence, and mapped Upload Buffer for (width x height) RGBA frames."
  [^Arena arena win-apis ^MemorySegment hwnd width height]
  (let [width     (long width)
        height    (long height)
        d3d12-lib (SymbolLookup/libraryLookup "d3d12.dll" arena)
        dxgi-lib  (SymbolLookup/libraryLookup "dxgi.dll" arena)
        iids      (alloc-iids arena)

        ;; 1. D3D12CreateDevice(NULL, D3D_FEATURE_LEVEL_11_0, &IID_ID3D12Device, &device)
        d3d12-create-device (w/lookup-fn d3d12-lib "D3D12CreateDevice"
                                         (FunctionDescriptor/of w/C_INT
                                                                (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_PTR])))
        pp-dev (out-ptr arena)
        _      (w/check-hr!
                (int (.invokeWithArguments d3d12-create-device
                                           (object-array [MemorySegment/NULL
                                                          (int d3d-feature-level-11-0)
                                                          (:device iids)
                                                          pp-dev])))
                "D3D12CreateDevice")
        device (read-ptr pp-dev)

        ;; 2. CreateDXGIFactory1(&IID_IDXGIFactory4, &factory)
        create-factory (w/lookup-fn dxgi-lib "CreateDXGIFactory1"
                                    (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        pp-fac  (out-ptr arena)
        _       (w/check-hr!
                 (int (.invokeWithArguments create-factory (object-array [(:factory4 iids) pp-fac])))
                 "CreateDXGIFactory1")
        factory (read-ptr pp-fac)

        ;; 3. ID3D12Device::CreateCommandQueue (vtable 8)
        q-desc  (.allocate arena 16 4) ;; Type=0 (DIRECT), Priority=0, Flags=0, NodeMask=0
        pp-q    (out-ptr arena)
        ^MethodHandle f-cq (w/vtable-fn device 8 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        _       (w/check-hr!
                 (int (.invokeWithArguments f-cq (object-array [device q-desc (:cmd-queue iids) pp-q])))
                 "CreateCommandQueue")
        cmd-queue (read-ptr pp-q)

        ;; 4. IDXGIFactory4::CreateSwapChainForHwnd (vtable 15)
        sc-desc (.allocate arena 48 4)
        _       (do
                  (.set sc-desc w/C_INT 0  (int width))
                  (.set sc-desc w/C_INT 4  (int height))
                  (.set sc-desc w/C_INT 8  (int dxgi-format-r8g8b8a8-unorm))
                  (.set sc-desc w/C_INT 12 (int 0))    ;; Stereo = FALSE
                  (.set sc-desc w/C_INT 16 (int 1))    ;; SampleDesc.Count = 1
                  (.set sc-desc w/C_INT 20 (int 0))    ;; SampleDesc.Quality = 0
                  (.set sc-desc w/C_INT 24 (int 0x20)) ;; DXGI_USAGE_RENDER_TARGET_OUTPUT
                  (.set sc-desc w/C_INT 28 (int buffer-count))
                  (.set sc-desc w/C_INT 32 (int 0))    ;; DXGI_SCALING_STRETCH
                  (.set sc-desc w/C_INT 36 (int 4))    ;; DXGI_SWAP_EFFECT_FLIP_DISCARD
                  (.set sc-desc w/C_INT 40 (int 0))
                  (.set sc-desc w/C_INT 44 (int 0)))
        pp-sc1  (out-ptr arena)
        ^MethodHandle f-sc (w/vtable-fn factory 15 (FunctionDescriptor/of w/C_INT
                                                                          (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        _       (w/check-hr!
                 (int (.invokeWithArguments f-sc (object-array [factory cmd-queue hwnd sc-desc
                                                                MemorySegment/NULL MemorySegment/NULL pp-sc1])))
                 "CreateSwapChainForHwnd")
        sc1     (read-ptr pp-sc1)

        ;; QueryInterface -> IDXGISwapChain3 (vtable 0)
        pp-sc3  (out-ptr arena)
        ^MethodHandle f-qi (w/vtable-fn sc1 0 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        _       (w/check-hr!
                 (int (.invokeWithArguments f-qi (object-array [sc1 (:swap3 iids) pp-sc3])))
                 "QueryInterface(IDXGISwapChain3)")
        swap3   (read-ptr pp-sc3)
        _       (w/com-release! sc1)

        ;; 5. Get backbuffers 0 and 1 (IDXGISwapChain::GetBuffer vtable 9)
        ^MethodHandle f-get-buf (w/vtable-fn swap3 9 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_PTR])))
        backbuffers (mapv (fn [idx]
                            (let [pp (out-ptr arena)]
                              (w/check-hr!
                               (int (.invokeWithArguments f-get-buf (object-array [swap3 (int idx) (:resource iids) pp])))
                               (str "SwapChain::GetBuffer(" idx ")"))
                              (read-ptr pp)))
                          (range buffer-count))

        ;; 6. CreateCommandAllocator (vtable 9)
        pp-ca   (out-ptr arena)
        ^MethodHandle f-ca (w/vtable-fn device 9 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_PTR])))
        _       (w/check-hr!
                 (int (.invokeWithArguments f-ca (object-array [device (int 0) (:cmd-alloc iids) pp-ca])))
                 "CreateCommandAllocator")
        cmd-alloc (read-ptr pp-ca)

        ;; 7. CreateCommandList (vtable 12) & Close immediately (vtable 9)
        pp-cl   (out-ptr arena)
        ^MethodHandle f-cl (w/vtable-fn device 12 (FunctionDescriptor/of w/C_INT
                                                                         (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        _       (w/check-hr!
                 (int (.invokeWithArguments f-cl (object-array [device (int 0) (int 0) cmd-alloc
                                                                MemorySegment/NULL (:cmd-list iids) pp-cl])))
                 "CreateCommandList")
        cmd-list (read-ptr pp-cl)
        ^MethodHandle f-cl-close (w/vtable-fn cmd-list 9 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        _       (w/check-hr! (int (.invokeWithArguments f-cl-close (object-array [cmd-list]))) "CommandList::Close")

        ;; 8. CreateFence (vtable 36) + Win32 Event
        pp-f    (out-ptr arena)
        ^MethodHandle f-cf (w/vtable-fn device 36 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_INT w/C_PTR w/C_PTR])))
        _       (w/check-hr!
                 (int (.invokeWithArguments f-cf (object-array [device (long 0) (int 0) (:fence iids) pp-f])))
                 "CreateFence")
        fence   (read-ptr pp-f)
        fence-event ^MemorySegment (.invokeWithArguments ^MethodHandle (:create-event win-apis)
                                                         (object-array [MemorySegment/NULL (int 0) (int 0) MemorySegment/NULL]))

        ;; 9. CreateCommittedResource (vtable 27) for 256-byte row-pitch aligned UPLOAD buffer
        row-pitch   (align-256 (* width 4))
        upload-size (* row-pitch height)
        heap-props  (.allocate arena 20 4)
        _           (do
                      (.set heap-props w/C_INT 0  (int 2)) ;; D3D12_HEAP_TYPE_UPLOAD
                      (.set heap-props w/C_INT 12 (int 1))
                      (.set heap-props w/C_INT 16 (int 1)))
        res-desc    (.allocate arena 56 8)
        _           (do
                      (.set res-desc w/C_INT   0  (int 1))  ;; D3D12_RESOURCE_DIMENSION_BUFFER
                      (.set res-desc w/C_LONG  8  (long 0)) ;; Alignment
                      (.set res-desc w/C_LONG  16 (long upload-size))
                      (.set res-desc w/C_INT   24 (int 1))  ;; Height
                      (.set res-desc w/C_SHORT 28 (short 1)) ;; DepthOrArraySize
                      (.set res-desc w/C_SHORT 30 (short 1)) ;; MipLevels
                      (.set res-desc w/C_INT   32 (int 0))  ;; DXGI_FORMAT_UNKNOWN
                      (.set res-desc w/C_INT   36 (int 1))  ;; SampleDesc.Count
                      (.set res-desc w/C_INT   40 (int 0))  ;; SampleDesc.Quality
                      (.set res-desc w/C_INT   44 (int 1))  ;; D3D12_TEXTURE_LAYOUT_ROW_MAJOR
                      (.set res-desc w/C_INT   48 (int 0)))
        pp-up       (out-ptr arena)
        ^MethodHandle f-ccr (w/vtable-fn device 27
                                         (FunctionDescriptor/of w/C_INT
                                                                (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_INT w/C_PTR w/C_INT w/C_PTR w/C_PTR w/C_PTR])))
        _           (w/check-hr!
                     (int (.invokeWithArguments f-ccr (object-array [device heap-props (int 0) res-desc
                                                                     (int d3d12-resource-state-generic-read)
                                                                     MemorySegment/NULL (:resource iids) pp-up])))
                     "CreateCommittedResource(UploadBuffer)")
        upload-buf  (read-ptr pp-up)

        ;; Map upload buffer permanently (vtable 8)
        pp-mapped   (out-ptr arena)
        read-range  (.allocate arena 16 8) ;; {Begin=0, End=0}
        ^MethodHandle f-map (w/vtable-fn upload-buf 8 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_PTR])))
        _           (w/check-hr!
                     (int (.invokeWithArguments f-map (object-array [upload-buf (int 0) read-range pp-mapped])))
                     "UploadBuffer::Map")
        mapped-seg  (.reinterpret (read-ptr pp-mapped) upload-size)

        ;; Pre-allocate reusable per-frame structs
        barrier-buf (.allocate arena 32 8)
        dst-loc     (.allocate arena 48 8)
        src-loc     (.allocate arena 48 8)
        cl-arr      (.allocate arena 8 8)]
    (.set cl-arr w/C_PTR 0 cmd-list)
    ;; Configure static fields of src-loc (PLACED_FOOTPRINT on upload-buf)
    (.set src-loc w/C_PTR  0  upload-buf)
    (.set src-loc w/C_INT  8  (int 1)) ;; D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT
    (.set src-loc w/C_LONG 16 (long 0))
    (.set src-loc w/C_INT  24 (int dxgi-format-r8g8b8a8-unorm))
    (.set src-loc w/C_INT  28 (int width))
    (.set src-loc w/C_INT  32 (int height))
    (.set src-loc w/C_INT  36 (int 1))
    (.set src-loc w/C_INT  40 (int row-pitch))

    {:width       width
     :height      height
     :row-pitch   row-pitch
     :device      device
     :factory     factory
     :cmd-queue   cmd-queue
     :swap3       swap3
     :backbuffers backbuffers
     :cmd-alloc   cmd-alloc
     :cmd-list    cmd-list
     :fence       fence
     :fence-event fence-event
     :fence-val   (atom 0)
     :upload-buf  upload-buf
     :mapped-seg  mapped-seg
     :barrier-buf barrier-buf
     :dst-loc     dst-loc
     :src-loc     src-loc
     :cl-arr      cl-arr
     :win-apis    win-apis
     ;; Pre-resolved hot-path MethodHandles
     :fns {:ca-reset      (w/vtable-fn cmd-alloc 8 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
           :cl-reset      (w/vtable-fn cmd-list 10 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
           :cl-close      f-cl-close
           :cl-barrier    (w/vtable-fn cmd-list 26 (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR])))
           :cl-copy-tex   (w/vtable-fn cmd-list 16 (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_INT w/C_INT w/C_INT w/C_PTR w/C_PTR])))
           :q-exec        (w/vtable-fn cmd-queue 10 (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR])))
           :q-signal      (w/vtable-fn cmd-queue 14 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_LONG])))
           :sc-present    (w/vtable-fn swap3 8  (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT])))
           :sc-back-idx   (w/vtable-fn swap3 36 (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
           :f-completed   (w/vtable-fn fence 8  (FunctionDescriptor/of w/C_LONG (into-array MemoryLayout [w/C_PTR])))
           :f-set-event   (w/vtable-fn fence 9  (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))}}))

(defn- set-barrier!
  [^MemorySegment buf ^MemorySegment resource ^long before ^long after]
  (.set buf w/C_INT 0  (int 0))          ;; TRANSITION
  (.set buf w/C_INT 4  (int 0))          ;; NONE
  (.set buf w/C_PTR 8  resource)
  (.set buf w/C_INT 16 (int 0))          ;; Subresource 0
  (.set buf w/C_INT 20 (int before))
  (.set buf w/C_INT 24 (int after)))

(defn render-rgba-frame!
  "Copy a tightly-packed (width * height * 4) RGBA byte[] frame into the D3D12 Upload Buffer,
   GPU-blit it onto the current SwapChain backbuffer via CopyTextureRegion, Present, and Fence-sync."
  [{:keys [width height row-pitch cmd-queue swap3 backbuffers cmd-alloc cmd-list
           fence fence-event fence-val ^MemorySegment mapped-seg
           ^MemorySegment barrier-buf ^MemorySegment dst-loc ^MemorySegment src-loc
           ^MemorySegment cl-arr win-apis fns]}
   ^bytes rgba-bytes]
  (let [src-stride (* ^long width 4)]
    ;; 1. Copy RGBA rows into 256-byte aligned mapped GPU upload memory
    (if (= src-stride ^long row-pitch)
      (MemorySegment/copy rgba-bytes 0 mapped-seg w/C_BYTE 0 (alength rgba-bytes))
      (dotimes [y (int height)]
        (MemorySegment/copy rgba-bytes (* y src-stride)
                            mapped-seg w/C_BYTE (* y ^long row-pitch)
                            src-stride)))

    ;; 2. Acquire current backbuffer
    (let [bb-idx (int (.invokeWithArguments ^MethodHandle (:sc-back-idx fns) (object-array [swap3])))
          bb     ^MemorySegment (nth backbuffers bb-idx)]

      ;; 3. Reset allocator & command list
      (w/check-hr! (int (.invokeWithArguments ^MethodHandle (:ca-reset fns) (object-array [cmd-alloc]))) "CommandAllocator::Reset")
      (w/check-hr! (int (.invokeWithArguments ^MethodHandle (:cl-reset fns) (object-array [cmd-list cmd-alloc MemorySegment/NULL]))) "CommandList::Reset")

      ;; 4. Barrier: PRESENT -> COPY_DEST
      (set-barrier! barrier-buf bb d3d12-resource-state-present d3d12-resource-state-copy-dest)
      (.invokeWithArguments ^MethodHandle (:cl-barrier fns) (object-array [cmd-list (int 1) barrier-buf]))

      ;; 5. CopyTextureRegion: Upload Buffer -> Backbuffer
      (.set dst-loc w/C_PTR 0 bb)
      (.set dst-loc w/C_INT 8 (int 0)) ;; SUBRESOURCE_INDEX
      (.set dst-loc w/C_INT 16 (int 0))
      (.invokeWithArguments ^MethodHandle (:cl-copy-tex fns)
                            (object-array [cmd-list dst-loc (int 0) (int 0) (int 0) src-loc MemorySegment/NULL]))

      ;; 6. Barrier: COPY_DEST -> PRESENT
      (set-barrier! barrier-buf bb d3d12-resource-state-copy-dest d3d12-resource-state-present)
      (.invokeWithArguments ^MethodHandle (:cl-barrier fns) (object-array [cmd-list (int 1) barrier-buf]))

      ;; 7. Close & Execute
      (w/check-hr! (int (.invokeWithArguments ^MethodHandle (:cl-close fns) (object-array [cmd-list]))) "CommandList::Close")
      (.invokeWithArguments ^MethodHandle (:q-exec fns) (object-array [cmd-queue (int 1) cl-arr]))

      ;; 8. Present (vsync=1)
      (w/check-hr! (int (.invokeWithArguments ^MethodHandle (:sc-present fns) (object-array [swap3 (int 1) (int 0)]))) "SwapChain::Present")

      ;; 9. GPU Fence wait
      (let [target (long (swap! fence-val inc))]
        (w/check-hr! (int (.invokeWithArguments ^MethodHandle (:q-signal fns) (object-array [cmd-queue fence target]))) "CommandQueue::Signal")
        (let [completed (long (.invokeWithArguments ^MethodHandle (:f-completed fns) (object-array [fence])))]
          (when (< completed target)
            (w/check-hr! (int (.invokeWithArguments ^MethodHandle (:f-set-event fns) (object-array [fence target fence-event]))) "Fence::SetEventOnCompletion")
            (.invokeWithArguments ^MethodHandle (:wait-single win-apis) (object-array [fence-event (unchecked-int 0xFFFFFFFF)]))))))))

(defn destroy-renderer!
  [{:keys [upload-buf fence fence-event cmd-list cmd-alloc backbuffers swap3 cmd-queue factory device win-apis]}]
  (doseq [bb backbuffers] (w/com-release! bb))
  (w/com-release! upload-buf)
  (w/com-release! fence)
  (when fence-event
    (.invokeWithArguments ^MethodHandle (:close-handle win-apis) (object-array [fence-event])))
  (w/com-release! cmd-list)
  (w/com-release! cmd-alloc)
  (w/com-release! swap3)
  (w/com-release! cmd-queue)
  (w/com-release! factory)
  (w/com-release! device))
