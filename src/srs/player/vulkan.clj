(ns srs.player.vulkan
  "Pure Clojure Vulkan GPU renderer via Java 21 Foreign Function & Memory API (vulkan-1.dll).
   Uploads video frames into a HOST_VISIBLE|HOST_COHERENT staging VkBuffer -> DEVICE_LOCAL VkImage,
   hardware-scales via vkCmdBlitImage (VK_FILTER_LINEAR) onto VkSwapchainKHR, and automatically
   recreates the swapchain on live window resize/maximize/minimize."
  (:require [srs.player.win32 :as w])
  (:import [java.lang.foreign Arena FunctionDescriptor MemoryLayout MemorySegment SymbolLookup ValueLayout ValueLayout$OfFloat]
           [java.lang.invoke MethodHandle]
           [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(def ^:private ^ValueLayout$OfFloat C_FLOAT ValueLayout/JAVA_FLOAT)

(def ^:const vk-format-r8g8b8a8-unorm 37)
(def ^:const vk-format-b8g8b8a8-unorm 44)
(def ^:const vk-image-layout-undefined            0)
(def ^:const vk-image-layout-transfer-src-optimal 6)
(def ^:const vk-image-layout-transfer-dst-optimal 7)
(def ^:const vk-image-layout-present-src-khr      1000001002)
(def ^:const vk-pipeline-stage-top-of-pipe        0x0001)
(def ^:const vk-pipeline-stage-transfer           0x1000)
(def ^:const vk-pipeline-stage-bottom-of-pipe     0x2000)
(def ^:const vk-access-transfer-read              0x0800)
(def ^:const vk-access-transfer-write             0x1000)
(def ^:const vk-filter-linear                     1)
(def ^:const vk-suboptimal-khr                    1000001003)
(def ^:const vk-error-out-of-date-khr             -1000001004)

(defn- alloc-cstr
  ^MemorySegment [^Arena arena ^String s]
  (let [bs  (.getBytes (str s "\u0000") StandardCharsets/UTF_8)
        seg (.allocate arena (alength bs) 1)]
    (MemorySegment/copy bs 0 seg w/C_BYTE 0 (alength bs))
    seg))

(defn- alloc-cstr-array
  ^MemorySegment [^Arena arena strs]
  (let [arr (.allocate arena (* (count strs) 8) 8)]
    (doseq [[i s] (map-indexed vector strs)]
      (.set arr w/C_PTR (long (* (long i) 8)) (alloc-cstr arena s)))
    arr))

(defn- check-vk!
  [^long res ^String label]
  (when (neg? res)
    (throw (ex-info (str label " failed with VkResult " res) {:vk-result res :label label})))
  res)

(defn- resolve-inst-fn
  ^MethodHandle [^MethodHandle get-inst-proc ^Arena arena ^MemorySegment instance ^String name ^FunctionDescriptor desc]
  (let [cname (alloc-cstr arena name)
        addr  ^MemorySegment (.invokeWithArguments get-inst-proc (object-array [instance cname]))]
    (when (= 0 (.address addr))
      (throw (ex-info (str "Vulkan instance proc not found: " name) {:name name})))
    (w/downcall addr desc)))

(defn- resolve-dev-fn
  ^MethodHandle [^MethodHandle get-dev-proc ^Arena arena ^MemorySegment device ^String name ^FunctionDescriptor desc]
  (let [cname (alloc-cstr arena name)
        addr  ^MemorySegment (.invokeWithArguments get-dev-proc (object-array [device cname]))]
    (when (= 0 (.address addr))
      (throw (ex-info (str "Vulkan device proc not found: " name) {:name name})))
    (w/downcall addr desc)))

(defn- find-memory-type
  ^long [^MemorySegment mem-props ^long type-bits ^long req-flags]
  (let [cnt (.get mem-props w/C_INT 0)]
    (or (first
         (for [i (range cnt)
               :let [flags (.get mem-props w/C_INT (long (+ 4 (* i 8))))]
               :when (and (not= 0 (bit-and type-bits (bit-shift-left 1 i)))
                          (= req-flags (bit-and flags req-flags)))]
           i))
        (throw (ex-info "No suitable Vulkan memory type found" {:req-flags req-flags})))))

(defn- build-swapchain!
  "Create (or recreate) VkSwapchainKHR matching current Win32 surface capabilities.
   Returns {:swapchain :sc-images :sc-w :sc-h} or nil if window is minimized (0x0)."
  [{:keys [^Arena arena phys surface device vk-fmt ^MemorySegment caps ^MemorySegment sc-ci
           ^MemorySegment p-sc ^MemorySegment p-icnt ^MemorySegment imgs-buf fns]}
   old-swapchain fallback-w fallback-h]
  (check-vk! (int (.invokeWithArguments ^MethodHandle (:surf-caps fns) (object-array [phys surface caps])))
             "vkGetPhysicalDeviceSurfaceCapabilitiesKHR")
  (let [min-imgs (max 2 (.get caps w/C_INT 0))
        cur-w    (.get caps w/C_INT 16)
        cur-h    (.get caps w/C_INT 20)
        sc-w     (long (if (= cur-w -1) fallback-w cur-w))
        sc-h     (long (if (= cur-h -1) fallback-h cur-h))]
    (when (and (pos? sc-w) (pos? sc-h))
      (.set sc-ci w/C_INT  0  1000001000)
      (.set sc-ci w/C_LONG 24 (long surface))
      (.set sc-ci w/C_INT  32 (int min-imgs))
      (.set sc-ci w/C_INT  36 (int vk-fmt))
      (.set sc-ci w/C_INT  40 0)
      (.set sc-ci w/C_INT  44 (int sc-w))
      (.set sc-ci w/C_INT  48 (int sc-h))
      (.set sc-ci w/C_INT  52 1)
      (.set sc-ci w/C_INT  56 0x12) ;; COLOR_ATTACHMENT | TRANSFER_DST
      (.set sc-ci w/C_INT  60 0)
      (.set sc-ci w/C_INT  80 1)
      (.set sc-ci w/C_INT  84 1)
      (.set sc-ci w/C_INT  88 2) ;; FIFO_KHR
      (.set sc-ci w/C_INT  92 1)
      (.set sc-ci w/C_LONG 96 (long (or old-swapchain 0)))
      (check-vk! (int (.invokeWithArguments ^MethodHandle (:create-sc fns) (object-array [device sc-ci MemorySegment/NULL p-sc])))
                 "vkCreateSwapchainKHR")
      (let [new-sc (.get p-sc w/C_LONG 0)]
        (when (and old-swapchain (not= 0 (long old-swapchain)))
          (.invokeWithArguments ^MethodHandle (:destroy-sc fns) (object-array [device (long old-swapchain) MemorySegment/NULL])))
        (check-vk! (int (.invokeWithArguments ^MethodHandle (:sc-images fns) (object-array [device new-sc p-icnt MemorySegment/NULL])))
                   "vkGetSwapchainImagesKHR(count)")
        (let [icnt (min 16 (.get p-icnt w/C_INT 0))]
          (.set p-icnt w/C_INT 0 (int icnt))
          (check-vk! (int (.invokeWithArguments ^MethodHandle (:sc-images fns) (object-array [device new-sc p-icnt imgs-buf])))
                     "vkGetSwapchainImagesKHR")
          {:swapchain new-sc
           :sc-images (mapv (fn [i] (.get imgs-buf w/C_LONG (long (* i 8)))) (range icnt))
           :sc-w      sc-w
           :sc-h      sc-h})))))

(defn create-renderer!
  "Initialize Vulkan Instance, Win32 Surface, Physical/Logical Device, Swapchain,
   Staging Buffer, GPU Source Image, Command Pool/Buffer, Semaphores, and Fence."
  [^Arena arena _win-apis ^MemorySegment hinstance ^MemorySegment hwnd width height]
  (let [video-w (long width)
        video-h (long height)
        vk-lib  (SymbolLookup/libraryLookup "vulkan-1.dll" arena)
        f-create-inst   (w/lookup-fn vk-lib "vkCreateInstance"
                                     (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        f-get-inst-proc (w/lookup-fn vk-lib "vkGetInstanceProcAddr"
                                     (FunctionDescriptor/of w/C_PTR (into-array MemoryLayout [w/C_PTR w/C_PTR])))

        ;; 1. VkInstance
        app-info (.allocate arena 48 8)
        _        (do
                   (.set app-info w/C_INT 0 0)
                   (.set app-info w/C_PTR 16 (alloc-cstr arena "srs-clj-vulkan"))
                   (.set app-info w/C_INT 24 1)
                   (.set app-info w/C_PTR 32 (alloc-cstr arena "srs-clj"))
                   (.set app-info w/C_INT 40 1)
                   (.set app-info w/C_INT 44 0x00401000))
        inst-exts (alloc-cstr-array arena ["VK_KHR_surface" "VK_KHR_win32_surface"])
        inst-ci   (.allocate arena 64 8)
        _         (do
                    (.set inst-ci w/C_INT 0 1)
                    (.set inst-ci w/C_PTR 24 app-info)
                    (.set inst-ci w/C_INT 48 2)
                    (.set inst-ci w/C_PTR 56 inst-exts))
        p-inst    (.allocate arena w/C_PTR)
        _         (check-vk! (int (.invokeWithArguments f-create-inst (object-array [inst-ci MemorySegment/NULL p-inst])))
                             "vkCreateInstance")
        instance  (.get p-inst w/C_PTR 0)

        ;; Instance functions
        f-destroy-inst (resolve-inst-fn f-get-inst-proc arena instance "vkDestroyInstance"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        f-create-surf  (resolve-inst-fn f-get-inst-proc arena instance "vkCreateWin32SurfaceKHR"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-destroy-surf (resolve-inst-fn f-get-inst-proc arena instance "vkDestroySurfaceKHR"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-enum-phys    (resolve-inst-fn f-get-inst-proc arena instance "vkEnumeratePhysicalDevices"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        f-qfam-props   (resolve-inst-fn f-get-inst-proc arena instance "vkGetPhysicalDeviceQueueFamilyProperties"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        f-surf-support (resolve-inst-fn f-get-inst-proc arena instance "vkGetPhysicalDeviceSurfaceSupportKHR"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_LONG w/C_PTR])))
        f-surf-formats (resolve-inst-fn f-get-inst-proc arena instance "vkGetPhysicalDeviceSurfaceFormatsKHR"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR w/C_PTR])))
        f-surf-caps    (resolve-inst-fn f-get-inst-proc arena instance "vkGetPhysicalDeviceSurfaceCapabilitiesKHR"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-mem-props    (resolve-inst-fn f-get-inst-proc arena instance "vkGetPhysicalDeviceMemoryProperties"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        f-create-dev   (resolve-inst-fn f-get-inst-proc arena instance "vkCreateDevice"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-get-dev-proc (resolve-inst-fn f-get-inst-proc arena instance "vkGetDeviceProcAddr"
                                        (FunctionDescriptor/of w/C_PTR (into-array MemoryLayout [w/C_PTR w/C_PTR])))

        ;; 2. Win32 Surface
        surf-ci (.allocate arena 40 8)
        _       (do
                  (.set surf-ci w/C_INT 0 1000009000)
                  (.set surf-ci w/C_PTR 24 hinstance)
                  (.set surf-ci w/C_PTR 32 hwnd))
        p-surf  (.allocate arena w/C_LONG)
        _       (check-vk! (int (.invokeWithArguments f-create-surf (object-array [instance surf-ci MemorySegment/NULL p-surf])))
                           "vkCreateWin32SurfaceKHR")
        surface (.get p-surf w/C_LONG 0)

        ;; 3. Physical Device & Queue Family
        p-cnt   (.allocate arena w/C_INT)
        _       (check-vk! (int (.invokeWithArguments f-enum-phys (object-array [instance p-cnt MemorySegment/NULL])))
                           "vkEnumeratePhysicalDevices(count)")
        gpu-cnt (.get p-cnt w/C_INT 0)
        _       (when (zero? gpu-cnt) (throw (ex-info "No Vulkan physical devices found" {})))
        gpus    (.allocate arena (* gpu-cnt 8) 8)
        _       (check-vk! (int (.invokeWithArguments f-enum-phys (object-array [instance p-cnt gpus])))
                           "vkEnumeratePhysicalDevices")
        phys    (.get gpus w/C_PTR 0)

        p-qcnt  (.allocate arena w/C_INT)
        _       (.invokeWithArguments f-qfam-props (object-array [phys p-qcnt MemorySegment/NULL]))
        qcnt    (.get p-qcnt w/C_INT 0)
        qprops  (.allocate arena (* qcnt 24) 4)
        _       (.invokeWithArguments f-qfam-props (object-array [phys p-qcnt qprops]))
        qfam    (or (first
                     (for [i (range qcnt)
                           :let [flags (.get qprops w/C_INT (long (* i 24)))
                                 p-sup (.allocate arena w/C_INT)
                                 _     (.invokeWithArguments f-surf-support (object-array [phys (int i) surface p-sup]))
                                 sup?  (pos? (.get p-sup w/C_INT 0))]
                           :when (and sup? (not= 0 (bit-and flags 1)))]
                       i))
                    (throw (ex-info "No Vulkan queue family supporting graphics + present" {})))

        ;; 4. Logical Device
        p-prio  (.allocate arena C_FLOAT)
        _       (.set p-prio C_FLOAT 0 (float 1.0))
        q-ci    (.allocate arena 40 8)
        _       (do
                  (.set q-ci w/C_INT 0 2)
                  (.set q-ci w/C_INT 20 (int qfam))
                  (.set q-ci w/C_INT 24 1)
                  (.set q-ci w/C_PTR 32 p-prio))
        dev-exts (alloc-cstr-array arena ["VK_KHR_swapchain"])
        dev-ci   (.allocate arena 72 8)
        _        (do
                   (.set dev-ci w/C_INT 0 3)
                   (.set dev-ci w/C_INT 20 1)
                   (.set dev-ci w/C_PTR 24 q-ci)
                   (.set dev-ci w/C_INT 48 1)
                   (.set dev-ci w/C_PTR 56 dev-exts))
        p-dev    (.allocate arena w/C_PTR)
        _        (check-vk! (int (.invokeWithArguments f-create-dev (object-array [phys dev-ci MemorySegment/NULL p-dev])))
                            "vkCreateDevice")
        device   (.get p-dev w/C_PTR 0)

        ;; Device functions
        f-destroy-dev   (resolve-dev-fn f-get-dev-proc arena device "vkDestroyDevice"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        f-dev-wait-idle (resolve-dev-fn f-get-dev-proc arena device "vkDeviceWaitIdle"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        f-get-queue     (resolve-dev-fn f-get-dev-proc arena device "vkGetDeviceQueue"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT w/C_PTR])))
        f-create-sc     (resolve-dev-fn f-get-dev-proc arena device "vkCreateSwapchainKHR"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-destroy-sc    (resolve-dev-fn f-get-dev-proc arena device "vkDestroySwapchainKHR"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-sc-images     (resolve-dev-fn f-get-dev-proc arena device "vkGetSwapchainImagesKHR"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR w/C_PTR])))
        f-acq-next      (resolve-dev-fn f-get-dev-proc arena device "vkAcquireNextImageKHR"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_LONG w/C_LONG w/C_LONG w/C_PTR])))
        f-q-submit      (resolve-dev-fn f-get-dev-proc arena device "vkQueueSubmit"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_LONG])))
        f-q-present     (resolve-dev-fn f-get-dev-proc arena device "vkQueuePresentKHR"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        f-create-buf    (resolve-dev-fn f-get-dev-proc arena device "vkCreateBuffer"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-destroy-buf   (resolve-dev-fn f-get-dev-proc arena device "vkDestroyBuffer"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-buf-mem-req   (resolve-dev-fn f-get-dev-proc arena device "vkGetBufferMemoryRequirements"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-create-img    (resolve-dev-fn f-get-dev-proc arena device "vkCreateImage"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-destroy-img   (resolve-dev-fn f-get-dev-proc arena device "vkDestroyImage"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-img-mem-req   (resolve-dev-fn f-get-dev-proc arena device "vkGetImageMemoryRequirements"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-bind-img-mem  (resolve-dev-fn f-get-dev-proc arena device "vkBindImageMemory"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_LONG w/C_LONG])))
        f-alloc-mem     (resolve-dev-fn f-get-dev-proc arena device "vkAllocateMemory"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-free-mem      (resolve-dev-fn f-get-dev-proc arena device "vkFreeMemory"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-bind-buf-mem  (resolve-dev-fn f-get-dev-proc arena device "vkBindBufferMemory"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_LONG w/C_LONG])))
        f-map-mem       (resolve-dev-fn f-get-dev-proc arena device "vkMapMemory"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_LONG w/C_LONG w/C_INT w/C_PTR])))
        f-create-pool   (resolve-dev-fn f-get-dev-proc arena device "vkCreateCommandPool"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-destroy-pool  (resolve-dev-fn f-get-dev-proc arena device "vkDestroyCommandPool"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-alloc-cb      (resolve-dev-fn f-get-dev-proc arena device "vkAllocateCommandBuffers"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR])))
        f-reset-cb      (resolve-dev-fn f-get-dev-proc arena device "vkResetCommandBuffer"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT])))
        f-begin-cb      (resolve-dev-fn f-get-dev-proc arena device "vkBeginCommandBuffer"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        f-end-cb        (resolve-dev-fn f-get-dev-proc arena device "vkEndCommandBuffer"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        f-cmd-barrier   (resolve-dev-fn f-get-dev-proc arena device "vkCmdPipelineBarrier"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout
                                                                               [w/C_PTR w/C_INT w/C_INT w/C_INT
                                                                                w/C_INT w/C_PTR w/C_INT w/C_PTR w/C_INT w/C_PTR])))
        f-cmd-copy      (resolve-dev-fn f-get-dev-proc arena device "vkCmdCopyBufferToImage"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout
                                                                               [w/C_PTR w/C_LONG w/C_LONG w/C_INT w/C_INT w/C_PTR])))
        f-cmd-blit      (resolve-dev-fn f-get-dev-proc arena device "vkCmdBlitImage"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout
                                                                               [w/C_PTR w/C_LONG w/C_INT w/C_LONG w/C_INT w/C_INT w/C_PTR w/C_INT])))
        f-cmd-clear     (resolve-dev-fn f-get-dev-proc arena device "vkCmdClearColorImage"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout
                                                                               [w/C_PTR w/C_LONG w/C_INT w/C_PTR w/C_INT w/C_PTR])))
        f-create-sem    (resolve-dev-fn f-get-dev-proc arena device "vkCreateSemaphore"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-destroy-sem   (resolve-dev-fn f-get-dev-proc arena device "vkDestroySemaphore"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-create-fence  (resolve-dev-fn f-get-dev-proc arena device "vkCreateFence"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR w/C_PTR w/C_PTR])))
        f-destroy-fence (resolve-dev-fn f-get-dev-proc arena device "vkDestroyFence"
                                        (FunctionDescriptor/ofVoid (into-array MemoryLayout [w/C_PTR w/C_LONG w/C_PTR])))
        f-wait-fences   (resolve-dev-fn f-get-dev-proc arena device "vkWaitForFences"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR w/C_INT w/C_LONG])))
        f-reset-fences  (resolve-dev-fn f-get-dev-proc arena device "vkResetFences"
                                        (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT w/C_PTR])))

        p-queue (.allocate arena w/C_PTR)
        _       (.invokeWithArguments f-get-queue (object-array [device (int qfam) (int 0) p-queue]))
        queue   (.get p-queue w/C_PTR 0)

        ;; 5. Surface Format & Initial Swapchain
        p-fcnt  (.allocate arena w/C_INT)
        _       (check-vk! (int (.invokeWithArguments f-surf-formats (object-array [phys surface p-fcnt MemorySegment/NULL])))
                           "vkGetPhysicalDeviceSurfaceFormatsKHR(count)")
        fcnt    (.get p-fcnt w/C_INT 0)
        fmts    (.allocate arena (* fcnt 8) 4)
        _       (check-vk! (int (.invokeWithArguments f-surf-formats (object-array [phys surface p-fcnt fmts])))
                           "vkGetPhysicalDeviceSurfaceFormatsKHR")
        avail-fmts (set (for [i (range fcnt)] (.get fmts w/C_INT (long (* i 8)))))
        [vk-fmt pix-fmt] (cond
                           (contains? avail-fmts vk-format-r8g8b8a8-unorm) [vk-format-r8g8b8a8-unorm "rgba"]
                           (contains? avail-fmts vk-format-b8g8b8a8-unorm) [vk-format-b8g8b8a8-unorm "bgra"]
                           :else [(.get fmts w/C_INT 0) "bgra"])

        caps     (.allocate arena 52 4)
        sc-ci    (.allocate arena 104 8)
        p-sc     (.allocate arena w/C_LONG)
        p-icnt   (.allocate arena w/C_INT)
        imgs-buf (.allocate arena (* 16 8) 8)

        ;; 6. Staging Buffer + DEVICE_LOCAL Source Image (fixed video-w x video-h)
        mem-props (.allocate arena 520 4)
        _         (.invokeWithArguments f-mem-props (object-array [phys mem-props]))

        buf-size (* video-w video-h 4)
        buf-ci   (.allocate arena 56 8)
        _        (do
                   (.set buf-ci w/C_INT  0  12)
                   (.set buf-ci w/C_LONG 24 buf-size)
                   (.set buf-ci w/C_INT  32 1)
                   (.set buf-ci w/C_INT  36 0))
        p-buf    (.allocate arena w/C_LONG)
        _        (check-vk! (int (.invokeWithArguments f-create-buf (object-array [device buf-ci MemorySegment/NULL p-buf])))
                            "vkCreateBuffer")
        staging-buf (.get p-buf w/C_LONG 0)

        mem-req  (.allocate arena 24 8)
        _        (.invokeWithArguments f-buf-mem-req (object-array [device staging-buf mem-req]))
        alloc-ci (.allocate arena 32 8)
        _        (do
                   (.set alloc-ci w/C_INT  0  5)
                   (.set alloc-ci w/C_LONG 16 (.get mem-req w/C_LONG 0))
                   (.set alloc-ci w/C_INT  24 (int (find-memory-type mem-props (.get mem-req w/C_INT 16) 0x06))))
        p-mem    (.allocate arena w/C_LONG)
        _        (check-vk! (int (.invokeWithArguments f-alloc-mem (object-array [device alloc-ci MemorySegment/NULL p-mem])))
                            "vkAllocateMemory(staging)")
        staging-mem (.get p-mem w/C_LONG 0)
        _        (check-vk! (int (.invokeWithArguments f-bind-buf-mem (object-array [device staging-buf staging-mem (long 0)])))
                            "vkBindBufferMemory")
        pp-map   (.allocate arena w/C_PTR)
        _        (check-vk! (int (.invokeWithArguments f-map-mem (object-array [device staging-mem (long 0) buf-size (int 0) pp-map])))
                            "vkMapMemory")
        mapped-seg (.reinterpret (.get pp-map w/C_PTR 0) buf-size)

        ;; Source GPU VkImage (video-w x video-h, DEVICE_LOCAL, TRANSFER_SRC | TRANSFER_DST)
        img-ci   (.allocate arena 88 8)
        _        (do
                   (.set img-ci w/C_INT 0  14) ;; VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO
                   (.set img-ci w/C_INT 20 1)  ;; VK_IMAGE_TYPE_2D
                   (.set img-ci w/C_INT 24 (int vk-fmt))
                   (.set img-ci w/C_INT 28 (int video-w))
                   (.set img-ci w/C_INT 32 (int video-h))
                   (.set img-ci w/C_INT 36 1)
                   (.set img-ci w/C_INT 40 1)
                   (.set img-ci w/C_INT 44 1)
                   (.set img-ci w/C_INT 48 1)
                   (.set img-ci w/C_INT 52 0)  ;; OPTIMAL
                   (.set img-ci w/C_INT 56 3)  ;; TRANSFER_SRC | TRANSFER_DST
                   (.set img-ci w/C_INT 60 0)  ;; EXCLUSIVE
                   (.set img-ci w/C_INT 80 0)) ;; UNDEFINED
        p-img    (.allocate arena w/C_LONG)
        _        (check-vk! (int (.invokeWithArguments f-create-img (object-array [device img-ci MemorySegment/NULL p-img])))
                            "vkCreateImage(src)")
        src-img  (.get p-img w/C_LONG 0)
        _        (.invokeWithArguments f-img-mem-req (object-array [device src-img mem-req]))
        _        (do
                   (.set alloc-ci w/C_INT  0  5)
                   (.set alloc-ci w/C_LONG 16 (.get mem-req w/C_LONG 0))
                   (.set alloc-ci w/C_INT  24 (int (find-memory-type mem-props (.get mem-req w/C_INT 16) 0x01)))) ;; DEVICE_LOCAL
        p-imem   (.allocate arena w/C_LONG)
        _        (check-vk! (int (.invokeWithArguments f-alloc-mem (object-array [device alloc-ci MemorySegment/NULL p-imem])))
                            "vkAllocateMemory(src-img)")
        src-imem (.get p-imem w/C_LONG 0)
        _        (check-vk! (int (.invokeWithArguments f-bind-img-mem (object-array [device src-img src-imem (long 0)])))
                            "vkBindImageMemory(src)")

        ;; 7. Command Pool + Command Buffer
        pool-ci  (.allocate arena 24 8)
        _        (do
                   (.set pool-ci w/C_INT 0  39)
                   (.set pool-ci w/C_INT 16 2)
                   (.set pool-ci w/C_INT 20 (int qfam)))
        p-pool   (.allocate arena w/C_LONG)
        _        (check-vk! (int (.invokeWithArguments f-create-pool (object-array [device pool-ci MemorySegment/NULL p-pool])))
                            "vkCreateCommandPool")
        cmd-pool (.get p-pool w/C_LONG 0)

        cb-ai    (.allocate arena 32 8)
        _        (do
                   (.set cb-ai w/C_INT  0  40)
                   (.set cb-ai w/C_LONG 16 cmd-pool)
                   (.set cb-ai w/C_INT  24 0)
                   (.set cb-ai w/C_INT  28 1))
        p-cb     (.allocate arena w/C_PTR)
        _        (check-vk! (int (.invokeWithArguments f-alloc-cb (object-array [device cb-ai p-cb])))
                            "vkAllocateCommandBuffers")
        cmd-buf  (.get p-cb w/C_PTR 0)

        ;; 8. Semaphores + Fence
        sem-ci   (.allocate arena 24 8)
        _        (.set sem-ci w/C_INT 0 9)
        p-sem-a  (.allocate arena w/C_LONG)
        p-sem-b  (.allocate arena w/C_LONG)
        _        (check-vk! (int (.invokeWithArguments f-create-sem (object-array [device sem-ci MemorySegment/NULL p-sem-a]))) "vkCreateSemaphore(a)")
        _        (check-vk! (int (.invokeWithArguments f-create-sem (object-array [device sem-ci MemorySegment/NULL p-sem-b]))) "vkCreateSemaphore(b)")
        sem-avail (.get p-sem-a w/C_LONG 0)
        sem-done  (.get p-sem-b w/C_LONG 0)

        fence-ci (.allocate arena 24 8)
        _        (.set fence-ci w/C_INT 0 8)
        p-fence  (.allocate arena w/C_LONG)
        _        (check-vk! (int (.invokeWithArguments f-create-fence (object-array [device fence-ci MemorySegment/NULL p-fence]))) "vkCreateFence")
        fence    (.get p-fence w/C_LONG 0)

        ;; 9. Pre-allocate per-frame structs
        begin-info  (.allocate arena 32 8)
        _           (do (.set begin-info w/C_INT 0 42) (.set begin-info w/C_INT 16 1))
        barrier-buf (.allocate arena 72 8)
        _           (do
                      (.set barrier-buf w/C_INT 0  45)
                      (.set barrier-buf w/C_INT 32 (unchecked-int 0xFFFFFFFF))
                      (.set barrier-buf w/C_INT 36 (unchecked-int 0xFFFFFFFF))
                      (.set barrier-buf w/C_INT 48 1)
                      (.set barrier-buf w/C_INT 52 0)
                      (.set barrier-buf w/C_INT 56 1)
                      (.set barrier-buf w/C_INT 60 0)
                      (.set barrier-buf w/C_INT 64 1))
        copy-reg    (.allocate arena 56 8)
        _           (do
                      (.set copy-reg w/C_LONG 0  (long 0))
                      (.set copy-reg w/C_INT  16 1)
                      (.set copy-reg w/C_INT  28 1)
                      (.set copy-reg w/C_INT  44 (int video-w))
                      (.set copy-reg w/C_INT  48 (int video-h))
                      (.set copy-reg w/C_INT  52 1))
        blit-reg    (.allocate arena 80 4)
        _           (do
                      (.set blit-reg w/C_INT 0  1) ;; srcSubresource.aspectMask = COLOR
                      (.set blit-reg w/C_INT 12 1) ;; srcSubresource.layerCount = 1
                      (.set blit-reg w/C_INT 28 (int video-w))
                      (.set blit-reg w/C_INT 32 (int video-h))
                      (.set blit-reg w/C_INT 36 1)
                      (.set blit-reg w/C_INT 40 1) ;; dstSubresource.aspectMask = COLOR
                      (.set blit-reg w/C_INT 52 1) ;; dstSubresource.layerCount = 1
                      (.set blit-reg w/C_INT 76 1))
        clear-color (.allocate arena 16 4) ;; VkClearColorValue = 4 floats (0,0,0,1)
        _           (.set clear-color C_FLOAT 12 (float 1.0))
        clear-range (.allocate arena 20 4) ;; VkImageSubresourceRange
        _           (do
                      (.set clear-range w/C_INT 0  1) ;; COLOR_BIT
                      (.set clear-range w/C_INT 4  0)
                      (.set clear-range w/C_INT 8  1)
                      (.set clear-range w/C_INT 12 0)
                      (.set clear-range w/C_INT 16 1))
        p-stage     (.allocate arena w/C_INT)
        _           (.set p-stage w/C_INT 0 (int vk-pipeline-stage-transfer))
        p-img-idx   (.allocate arena w/C_INT)
        submit-info (.allocate arena 72 8)
        _           (do
                      (.set submit-info w/C_INT 0  4)
                      (.set submit-info w/C_INT 16 1)
                      (.set submit-info w/C_PTR 24 p-sem-a)
                      (.set submit-info w/C_PTR 32 p-stage)
                      (.set submit-info w/C_INT 40 1)
                      (.set submit-info w/C_PTR 48 p-cb)
                      (.set submit-info w/C_INT 56 1)
                      (.set submit-info w/C_PTR 64 p-sem-b))
        present-info (.allocate arena 64 8)
        _            (do
                       (.set present-info w/C_INT 0  1000001001)
                       (.set present-info w/C_INT 16 1)
                       (.set present-info w/C_PTR 24 p-sem-b)
                       (.set present-info w/C_INT 32 1)
                       (.set present-info w/C_PTR 40 p-sc)
                       (.set present-info w/C_PTR 48 p-img-idx))

        fns {:surf-caps     f-surf-caps
             :create-sc     f-create-sc
             :destroy-sc    f-destroy-sc
             :sc-images     f-sc-images
             :acq-next      f-acq-next
             :reset-cb      f-reset-cb
             :begin-cb      f-begin-cb
             :end-cb        f-end-cb
             :cmd-barrier   f-cmd-barrier
             :cmd-copy      f-cmd-copy
             :cmd-blit      f-cmd-blit
             :cmd-clear     f-cmd-clear
             :q-submit      f-q-submit
             :q-present     f-q-present
             :wait-fences   f-wait-fences
             :reset-fences  f-reset-fences
             :dev-wait-idle f-dev-wait-idle
             :destroy-fence f-destroy-fence
             :destroy-sem   f-destroy-sem
             :destroy-pool  f-destroy-pool
             :destroy-img   f-destroy-img
             :destroy-buf   f-destroy-buf
             :free-mem      f-free-mem
             :destroy-dev   f-destroy-dev
             :destroy-surf  f-destroy-surf
             :destroy-inst  f-destroy-inst}
        ctx {:arena        arena
             :phys         phys
             :surface      surface
             :device       device
             :vk-fmt       vk-fmt
             :caps         caps
             :sc-ci        sc-ci
             :p-sc         p-sc
             :p-icnt       p-icnt
             :imgs-buf     imgs-buf
             :fns          fns}
        sc-state (atom (build-swapchain! ctx 0 video-w video-h))]
    {:backend      :vulkan
     :pix-fmt      pix-fmt
     :width        video-w
     :height       video-h
     :row-pitch    (* video-w 4)
     :instance     instance
     :surface      surface
     :device       device
     :queue        queue
     :sc-ctx       ctx
     :sc-state     sc-state
     :staging-buf  staging-buf
     :staging-mem  staging-mem
     :src-img      src-img
     :src-imem     src-imem
     :mapped-seg   mapped-seg
     :cmd-pool     cmd-pool
     :cmd-buf      cmd-buf
     :sem-avail    sem-avail
     :sem-done     sem-done
     :fence        fence
     :p-fence      p-fence
     :p-img-idx    p-img-idx
     :begin-info   begin-info
     :barrier-buf  barrier-buf
     :copy-reg     copy-reg
     :blit-reg     blit-reg
     :clear-color  clear-color
     :clear-range  clear-range
     :submit-info  submit-info
     :present-info present-info
     :fns          fns}))

(defn- recreate-swapchain!
  [{:keys [device sc-ctx sc-state width height fns]}]
  (.invokeWithArguments ^MethodHandle (:dev-wait-idle fns) (object-array [device]))
  (let [old-sc (:swapchain @sc-state)
        new-sc (build-swapchain! sc-ctx old-sc width height)]
    (when new-sc
      (reset! sc-state new-sc))))

(defn- barrier!
  [^MethodHandle cmd-barrier cmd-buf ^MemorySegment barrier-buf img src-stage dst-stage src-acc dst-acc old-lay new-lay]
  (.set barrier-buf w/C_INT  16 (int src-acc))
  (.set barrier-buf w/C_INT  20 (int dst-acc))
  (.set barrier-buf w/C_INT  24 (int old-lay))
  (.set barrier-buf w/C_INT  28 (int new-lay))
  (.set barrier-buf w/C_LONG 40 (long img))
  (.invokeWithArguments cmd-barrier
                        (object-array [cmd-buf (int src-stage) (int dst-stage) (int 0)
                                       (int 0) MemorySegment/NULL (int 0) MemorySegment/NULL (int 1) barrier-buf])))

(defn render-frame!
  "Copy tightly-packed (width * height * 4) pixel frame into Vulkan staging buffer,
   upload to GPU src-image, hardware-scale via vkCmdBlitImage onto Swapchain, and Present.
   Automatically recreates Swapchain on window resize."
  [{:keys [width height device queue sc-state staging-buf src-img ^MemorySegment mapped-seg cmd-buf
           sem-avail fence ^MemorySegment p-fence ^MemorySegment p-img-idx
           ^MemorySegment begin-info ^MemorySegment barrier-buf ^MemorySegment copy-reg
           ^MemorySegment blit-reg ^MemorySegment clear-color ^MemorySegment clear-range
           ^MemorySegment submit-info ^MemorySegment present-info fns] :as renderer}
   ^bytes frame-bytes]
  (when-let [{:keys [swapchain sc-images sc-w sc-h]} @sc-state]
    ;; 1. Copy pixels into mapped HOST_COHERENT Vulkan staging buffer
    (MemorySegment/copy frame-bytes 0 mapped-seg w/C_BYTE 0 (alength frame-bytes))

    ;; 2. Acquire next swapchain image (recreate if OUT_OF_DATE)
    (let [acq-res (int (.invokeWithArguments ^MethodHandle (:acq-next fns)
                                             (object-array [device (long swapchain) (long -1) (long sem-avail) (long 0) p-img-idx])))]
      (if (= acq-res vk-error-out-of-date-khr)
        (recreate-swapchain! renderer)
        (do
          (when (and (neg? acq-res) (not= acq-res vk-suboptimal-khr))
            (check-vk! acq-res "vkAcquireNextImageKHR"))
          (let [img-idx (.get p-img-idx w/C_INT 0)
                dst-img ^long (nth sc-images img-idx)
                ^MethodHandle cb-bar (:cmd-barrier fns)]
            ;; 3. Record command buffer
            (check-vk! (int (.invokeWithArguments ^MethodHandle (:reset-cb fns) (object-array [cmd-buf (int 0)]))) "vkResetCommandBuffer")
            (check-vk! (int (.invokeWithArguments ^MethodHandle (:begin-cb fns) (object-array [cmd-buf begin-info]))) "vkBeginCommandBuffer")

            ;; src-img: UNDEFINED -> TRANSFER_DST_OPTIMAL
            (barrier! cb-bar cmd-buf barrier-buf (long src-img)
                      vk-pipeline-stage-top-of-pipe vk-pipeline-stage-transfer
                      0 vk-access-transfer-write
                      vk-image-layout-undefined vk-image-layout-transfer-dst-optimal)

            ;; Copy staging buffer -> src-img (video-w x video-h)
            (.invokeWithArguments ^MethodHandle (:cmd-copy fns)
                                  (object-array [cmd-buf (long staging-buf) (long src-img) (int vk-image-layout-transfer-dst-optimal) (int 1) copy-reg]))

            ;; src-img: TRANSFER_DST_OPTIMAL -> TRANSFER_SRC_OPTIMAL
            (barrier! cb-bar cmd-buf barrier-buf (long src-img)
                      vk-pipeline-stage-transfer vk-pipeline-stage-transfer
                      vk-access-transfer-write vk-access-transfer-read
                      vk-image-layout-transfer-dst-optimal vk-image-layout-transfer-src-optimal)

            ;; dst-img: UNDEFINED -> TRANSFER_DST_OPTIMAL
            (barrier! cb-bar cmd-buf barrier-buf dst-img
                      vk-pipeline-stage-top-of-pipe vk-pipeline-stage-transfer
                      0 vk-access-transfer-write
                      vk-image-layout-undefined vk-image-layout-transfer-dst-optimal)

            ;; Clear swapchain image to black for letterbox/pillarbox bars
            (.invokeWithArguments ^MethodHandle (:cmd-clear fns)
                                  (object-array [cmd-buf dst-img (int vk-image-layout-transfer-dst-optimal)
                                                 clear-color (int 1) clear-range]))

            ;; GPU Blit (aspect-ratio-preserving centered linear scale)
            (let [vw    (double width)
                  vh    (double height)
                  sw    (long sc-w)
                  sh    (long sc-h)
                  scale (min (/ (double sw) vw) (/ (double sh) vh))
                  fit-w (max 1 (min sw (long (Math/round (* vw scale)))))
                  fit-h (max 1 (min sh (long (Math/round (* vh scale)))))
                  x0    (quot (- sw fit-w) 2)
                  y0    (quot (- sh fit-h) 2)
                  x1    (+ x0 fit-w)
                  y1    (+ y0 fit-h)]
              (.set blit-reg w/C_INT 56 (int x0))
              (.set blit-reg w/C_INT 60 (int y0))
              (.set blit-reg w/C_INT 68 (int x1))
              (.set blit-reg w/C_INT 72 (int y1)))
            (.invokeWithArguments ^MethodHandle (:cmd-blit fns)
                                  (object-array [cmd-buf (long src-img) (int vk-image-layout-transfer-src-optimal)
                                                 dst-img (int vk-image-layout-transfer-dst-optimal)
                                                 (int 1) blit-reg (int vk-filter-linear)]))

            ;; dst-img: TRANSFER_DST_OPTIMAL -> PRESENT_SRC_KHR
            (barrier! cb-bar cmd-buf barrier-buf dst-img
                      vk-pipeline-stage-transfer vk-pipeline-stage-bottom-of-pipe
                      vk-access-transfer-write 0
                      vk-image-layout-transfer-dst-optimal vk-image-layout-present-src-khr)

            (check-vk! (int (.invokeWithArguments ^MethodHandle (:end-cb fns) (object-array [cmd-buf]))) "vkEndCommandBuffer")

            ;; 4. Submit & wait Fence
            (check-vk! (int (.invokeWithArguments ^MethodHandle (:reset-fences fns) (object-array [device (int 1) p-fence]))) "vkResetFences")
            (check-vk! (int (.invokeWithArguments ^MethodHandle (:q-submit fns) (object-array [queue (int 1) submit-info (long fence)]))) "vkQueueSubmit")
            (check-vk! (int (.invokeWithArguments ^MethodHandle (:wait-fences fns) (object-array [device (int 1) p-fence (int 1) (long -1)]))) "vkWaitForFences")

            ;; 5. Present (recreate swapchain immediately if OUT_OF_DATE or SUBOPTIMAL)
            (let [pres-res (int (.invokeWithArguments ^MethodHandle (:q-present fns) (object-array [queue present-info])))]
              (cond
                (or (= pres-res vk-error-out-of-date-khr)
                    (= pres-res vk-suboptimal-khr)
                    (= acq-res vk-suboptimal-khr))
                (recreate-swapchain! renderer)

                (neg? pres-res)
                (check-vk! pres-res "vkQueuePresentKHR")

                :else :ok))))))))

(defn destroy-renderer!
  [{:keys [instance surface device sc-state staging-buf staging-mem src-img src-imem cmd-pool sem-avail sem-done fence fns]}]
  (try (.invokeWithArguments ^MethodHandle (:dev-wait-idle fns) (object-array [device])) (catch Exception _ nil))
  (.invokeWithArguments ^MethodHandle (:destroy-fence fns) (object-array [device (long fence) MemorySegment/NULL]))
  (.invokeWithArguments ^MethodHandle (:destroy-sem fns)   (object-array [device (long sem-avail) MemorySegment/NULL]))
  (.invokeWithArguments ^MethodHandle (:destroy-sem fns)   (object-array [device (long sem-done) MemorySegment/NULL]))
  (.invokeWithArguments ^MethodHandle (:destroy-pool fns)  (object-array [device (long cmd-pool) MemorySegment/NULL]))
  (.invokeWithArguments ^MethodHandle (:destroy-img fns)   (object-array [device (long src-img) MemorySegment/NULL]))
  (.invokeWithArguments ^MethodHandle (:free-mem fns)      (object-array [device (long src-imem) MemorySegment/NULL]))
  (.invokeWithArguments ^MethodHandle (:destroy-buf fns)   (object-array [device (long staging-buf) MemorySegment/NULL]))
  (.invokeWithArguments ^MethodHandle (:free-mem fns)      (object-array [device (long staging-mem) MemorySegment/NULL]))
  (when-let [sc (:swapchain @sc-state)]
    (.invokeWithArguments ^MethodHandle (:destroy-sc fns)  (object-array [device (long sc) MemorySegment/NULL])))
  (.invokeWithArguments ^MethodHandle (:destroy-dev fns)   (object-array [device MemorySegment/NULL]))
  (.invokeWithArguments ^MethodHandle (:destroy-surf fns)  (object-array [instance (long surface) MemorySegment/NULL]))
  (.invokeWithArguments ^MethodHandle (:destroy-inst fns)  (object-array [instance MemorySegment/NULL])))
