(ns srs.player.win32
  "Minimal Win32 + COM/GUID Foreign Function & Memory (Java 21 FFM) helpers."
  (:import [java.lang.foreign AddressLayout Arena FunctionDescriptor Linker Linker$Option MemoryLayout MemorySegment SymbolLookup ValueLayout ValueLayout$OfByte ValueLayout$OfInt ValueLayout$OfLong ValueLayout$OfShort]
           [java.lang.invoke MethodHandle]
           [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(def ^Linker linker (Linker/nativeLinker))

(def ^ValueLayout$OfByte  C_BYTE  ValueLayout/JAVA_BYTE)
(def ^ValueLayout$OfShort C_SHORT ValueLayout/JAVA_SHORT)
(def ^ValueLayout$OfInt   C_INT   ValueLayout/JAVA_INT)
(def ^ValueLayout$OfLong  C_LONG  ValueLayout/JAVA_LONG)
(def ^AddressLayout       C_PTR   ValueLayout/ADDRESS)

(defn downcall
  "Create a MethodHandle for a native function at MemorySegment address."
  ^MethodHandle [^MemorySegment addr ^FunctionDescriptor desc]
  (.downcallHandle linker addr desc (into-array java.lang.foreign.Linker$Option [])))

(defn lookup-fn
  ^MethodHandle [^SymbolLookup lib ^String sym ^FunctionDescriptor desc]
  (let [opt (.find lib sym)]
    (when-not (.isPresent opt)
      (throw (ex-info (str "Native symbol not found: " sym) {:symbol sym})))
    (downcall (.get opt) desc)))

(defn vtable-fn
  "Resolve COM method at 0-based vtable index on a COM object pointer."
  ^MethodHandle [^MemorySegment com-obj ^long index ^FunctionDescriptor desc]
  (let [obj-view (.reinterpret com-obj 8)
        vtable   (.reinterpret (.get obj-view C_PTR 0) (* (inc index) 8))
        fn-addr  (.get vtable C_PTR (* index 8))]
    (downcall fn-addr desc)))

(defn alloc-guid
  "Allocate a 16-byte Windows GUID in Arena from hex components (d1 d2 d3 [b0..b7])."
  ^MemorySegment [^Arena arena d1 d2 d3 bytes8]
  (let [seg (.allocate arena 16 4)]
    (.set seg C_INT 0 (unchecked-int (long d1)))
    (.set seg C_SHORT 4 (unchecked-short (long d2)))
    (.set seg C_SHORT 6 (unchecked-short (long d3)))
    (doseq [[i b] (map-indexed vector bytes8)]
      (.set seg C_BYTE (long (+ 8 (long i))) (unchecked-byte b)))
    seg))

(defn alloc-wide-str
  "Allocate a null-terminated UTF-16LE string in Arena."
  ^MemorySegment [^Arena arena ^String s]
  (let [bs  (.getBytes (str s "\u0000") StandardCharsets/UTF_16LE)
        seg (.allocate arena (alength bs) 2)]
    (MemorySegment/copy bs 0 seg C_BYTE 0 (alength bs))
    seg))

(defn check-hr!
  "Throw if HRESULT < 0."
  [^long hr ^String label]
  (when (neg? hr)
    (throw (ex-info (format "%s failed with HRESULT 0x%08X" label (bit-and hr 0xFFFFFFFF))
                    {:hresult hr :label label})))
  hr)

(defn com-release!
  "Call IUnknown::Release (vtable index 2) on a non-null COM pointer."
  [^MemorySegment obj]
  (when (and obj (not= 0 (.address obj)))
    (let [^MethodHandle f (vtable-fn obj 2 (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR])))]
      (.invokeWithArguments f (object-array [obj])))))

;; --- Win32 Window & Event helpers ---

(defn create-win32-apis
  [^Arena arena]
  (let [user32   (SymbolLookup/libraryLookup "user32.dll" arena)
        kernel32 (SymbolLookup/libraryLookup "kernel32.dll" arena)]
    {:get-module-handle (lookup-fn kernel32 "GetModuleHandleW"
                                   (FunctionDescriptor/of C_PTR (into-array MemoryLayout [C_PTR])))
     :create-event      (lookup-fn kernel32 "CreateEventW"
                                   (FunctionDescriptor/of C_PTR (into-array MemoryLayout [C_PTR C_INT C_INT C_PTR])))
     :wait-single       (lookup-fn kernel32 "WaitForSingleObject"
                                   (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR C_INT])))
     :close-handle      (lookup-fn kernel32 "CloseHandle"
                                   (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR])))
     :def-wnd-proc-addr (.get (.find user32 "DefWindowProcW"))
     :register-class    (lookup-fn user32 "RegisterClassExW"
                                   (FunctionDescriptor/of C_SHORT (into-array MemoryLayout [C_PTR])))
     :adjust-rect       (lookup-fn user32 "AdjustWindowRect"
                                   (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR C_INT C_INT])))
     :create-window     (lookup-fn user32 "CreateWindowExW"
                                   (FunctionDescriptor/of C_PTR (into-array MemoryLayout
                                                                            [C_INT C_PTR C_PTR C_INT
                                                                             C_INT C_INT C_INT C_INT
                                                                             C_PTR C_PTR C_PTR C_PTR])))
     :show-window       (lookup-fn user32 "ShowWindow"
                                   (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR C_INT])))
     :update-window     (lookup-fn user32 "UpdateWindow"
                                   (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR])))
     :is-window         (lookup-fn user32 "IsWindow"
                                   (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR])))
     :peek-message      (lookup-fn user32 "PeekMessageW"
                                   (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR C_PTR C_INT C_INT C_INT])))
     :translate-msg     (lookup-fn user32 "TranslateMessage"
                                   (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR])))
     :dispatch-msg      (lookup-fn user32 "DispatchMessageW"
                                   (FunctionDescriptor/of C_LONG (into-array MemoryLayout [C_PTR])))
     :destroy-window    (lookup-fn user32 "DestroyWindow"
                                   (FunctionDescriptor/of C_INT (into-array MemoryLayout [C_PTR])))}))

(def ^:const ws-overlapped-window 0x00CF0000)
(def ^:const cw-usedefault        (unchecked-int 0x80000000))
(def ^:const sw-show              5)
(def ^:const pm-remove            1)
(def ^:const wm-quit              0x0012)

(defn create-window!
  "Register a Win32 window class and create a visible client-area (width x height) window.
   Returns {:hwnd :hinstance :msg-buf :apis}."
  [^Arena arena apis ^String title width height]
  (let [hinst      ^MemorySegment (.invokeWithArguments ^MethodHandle (:get-module-handle apis)
                                                        (object-array [MemorySegment/NULL]))
        class-name (alloc-wide-str arena "SrsCljD3D12WindowClass")
        title-str  (alloc-wide-str arena title)
        ;; WNDCLASSEXW is 80 bytes on x64
        wc         (.allocate arena 80 8)]
    (.set wc C_INT 0 80)                                ;; cbSize
    (.set wc C_INT 4 3)                                 ;; style = CS_HREDRAW | CS_VREDRAW
    (.set wc C_PTR 8 ^MemorySegment (:def-wnd-proc-addr apis)) ;; lpfnWndProc
    (.set wc C_PTR 24 hinst)                            ;; hInstance
    (.set wc C_PTR 64 class-name)                       ;; lpszClassName
    (.invokeWithArguments ^MethodHandle (:register-class apis) (object-array [wc]))
    ;; Compute outer window size for exact client area (width x height)
    (let [rect (.allocate arena 16 4)]
      (.set rect C_INT 0 0)
      (.set rect C_INT 4 0)
      (.set rect C_INT 8 (int width))
      (.set rect C_INT 12 (int height))
      (.invokeWithArguments ^MethodHandle (:adjust-rect apis)
                            (object-array [rect (int ws-overlapped-window) (int 0)]))
      (let [win-w (- (.get rect C_INT 8) (.get rect C_INT 0))
            win-h (- (.get rect C_INT 12) (.get rect C_INT 4))
            hwnd  ^MemorySegment
            (.invokeWithArguments ^MethodHandle (:create-window apis)
                                  (object-array [(int 0)
                                                 class-name
                                                 title-str
                                                 (int ws-overlapped-window)
                                                 (int cw-usedefault)
                                                 (int cw-usedefault)
                                                 (int win-w)
                                                 (int win-h)
                                                 MemorySegment/NULL
                                                 MemorySegment/NULL
                                                 hinst
                                                 MemorySegment/NULL]))]
        (when (= 0 (.address hwnd))
          (throw (ex-info "CreateWindowExW returned NULL" {})))
        (.invokeWithArguments ^MethodHandle (:show-window apis) (object-array [hwnd (int sw-show)]))
        (.invokeWithArguments ^MethodHandle (:update-window apis) (object-array [hwnd]))
        {:hwnd      hwnd
         :hinstance hinst
         :msg-buf   (.allocate arena 48 8) ;; MSG struct = 48 bytes on x64
         :apis      apis}))))

(defn pump-messages!
  "Process all pending Win32 messages. Returns true while window is still alive."
  [{:keys [hwnd msg-buf apis]}]
  (loop []
    (let [has-msg (int (.invokeWithArguments ^MethodHandle (:peek-message apis)
                                             (object-array [msg-buf MemorySegment/NULL (int 0) (int 0) (int pm-remove)])))]
      (if (pos? has-msg)
        (let [msg-id (.get ^MemorySegment msg-buf C_INT 8)]
          (if (= msg-id wm-quit)
            false
            (do
              (.invokeWithArguments ^MethodHandle (:translate-msg apis) (object-array [msg-buf]))
              (.invokeWithArguments ^MethodHandle (:dispatch-msg apis) (object-array [msg-buf]))
              (recur))))
        (pos? (int (.invokeWithArguments ^MethodHandle (:is-window apis) (object-array [hwnd]))))))))
