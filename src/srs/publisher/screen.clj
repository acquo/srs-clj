(ns srs.publisher.screen
  "Pure Clojure Windows Desktop Screen Capture via Java 21 FFM (user32.dll + gdi32.dll).
   Captures the primary monitor, scales via StretchBlt (HALFTONE), reads top-down BGRA via GetDIBits,
   and converts directly into NV12 frames for Media Foundation H.264 encoding."
  (:require [srs.player.win32 :as w])
  (:import [java.lang.foreign Arena FunctionDescriptor MemoryLayout MemorySegment SymbolLookup]
           [java.lang.invoke MethodHandle]))

(set! *warn-on-reflection* true)

(def ^:const sm-cxscreen 0)
(def ^:const sm-cyscreen 1)
(def ^:const srccopy     0x00CC0020)
(def ^:const halftone    4)
(def ^:const dib-rgb-colors 0)

(defn bgra->nv12!
  "Convert top-down BGRA byte[] (width * height * 4) into NV12 byte[] (width * height * 3 / 2)."
  ^bytes [^bytes bgra width height ^bytes nv12-out]
  (let [w      (int width)
        h      (int height)
        uv-off (* w h)]
    (loop [y (int 0)]
      (when (< y h)
        (let [src-row (* y w 4)
              y-row   (* y w)
              even-y? (zero? (bit-and y 1))
              uv-row  (+ uv-off (* (unsigned-bit-shift-right y 1) w))]
          (loop [x (int 0)]
            (when (< x w)
              (let [si (+ src-row (bit-shift-left x 2))
                    B  (bit-and (int (aget bgra si)) 0xFF)
                    G  (bit-and (int (aget bgra (+ si 1))) 0xFF)
                    R  (bit-and (int (aget bgra (+ si 2))) 0xFF)
                    Y  (+ (bit-shift-right (+ (* 66 R) (* 129 G) (* 25 B) 128) 8) 16)]
                (aset-byte nv12-out (+ y-row x) (unchecked-byte (if (< Y 0) 0 (if (> Y 255) 255 Y))))
                (when (and even-y? (zero? (bit-and x 1)))
                  (let [U   (+ (bit-shift-right (+ (* -38 R) (* -74 G) (* 112 B) 128) 8) 128)
                        V   (+ (bit-shift-right (+ (* 112 R) (* -94 G) (* -18 B) 128) 8) 128)
                        uvi (+ uv-row x)]
                    (aset-byte nv12-out uvi       (unchecked-byte (if (< U 0) 0 (if (> U 255) 255 U))))
                    (aset-byte nv12-out (+ uvi 1) (unchecked-byte (if (< V 0) 0 (if (> V 255) 255 V))))))
                (recur (unchecked-inc-int x)))))
          (recur (unchecked-inc-int y)))))
    nv12-out))

(defn create-screen-capturer!
  "Initialize GDI desktop screen capturer targeting (dst-w x dst-h) NV12 output."
  [^Arena arena dst-w dst-h]
  (let [dw       (int dst-w)
        dh       (int dst-h)
        user32   (SymbolLookup/libraryLookup "user32.dll" arena)
        gdi32    (SymbolLookup/libraryLookup "gdi32.dll" arena)
        f-metrics (w/lookup-fn user32 "GetSystemMetrics"
                               (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_INT])))
        f-get-dc  (w/lookup-fn user32 "GetDC"
                               (FunctionDescriptor/of w/C_PTR (into-array MemoryLayout [w/C_PTR])))
        f-rel-dc  (w/lookup-fn user32 "ReleaseDC"
                               (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        f-comp-dc (w/lookup-fn gdi32 "CreateCompatibleDC"
                               (FunctionDescriptor/of w/C_PTR (into-array MemoryLayout [w/C_PTR])))
        f-del-dc  (w/lookup-fn gdi32 "DeleteDC"
                               (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        f-comp-bm (w/lookup-fn gdi32 "CreateCompatibleBitmap"
                               (FunctionDescriptor/of w/C_PTR (into-array MemoryLayout [w/C_PTR w/C_INT w/C_INT])))
        f-sel-obj (w/lookup-fn gdi32 "SelectObject"
                               (FunctionDescriptor/of w/C_PTR (into-array MemoryLayout [w/C_PTR w/C_PTR])))
        f-del-obj (w/lookup-fn gdi32 "DeleteObject"
                               (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR])))
        f-blt-mode (w/lookup-fn gdi32 "SetStretchBltMode"
                                (FunctionDescriptor/of w/C_INT (into-array MemoryLayout [w/C_PTR w/C_INT])))
        f-stretch (w/lookup-fn gdi32 "StretchBlt"
                               (FunctionDescriptor/of w/C_INT
                                                      (into-array MemoryLayout
                                                                  [w/C_PTR w/C_INT w/C_INT w/C_INT w/C_INT
                                                                   w/C_PTR w/C_INT w/C_INT w/C_INT w/C_INT w/C_INT])))
        f-dibits  (w/lookup-fn gdi32 "GetDIBits"
                               (FunctionDescriptor/of w/C_INT
                                                      (into-array MemoryLayout
                                                                  [w/C_PTR w/C_PTR w/C_INT w/C_INT w/C_PTR w/C_PTR w/C_INT])))

        src-w     (max 1 (int (.invokeWithArguments f-metrics (object-array [(int sm-cxscreen)]))))
        src-h     (max 1 (int (.invokeWithArguments f-metrics (object-array [(int sm-cyscreen)]))))
        screen-dc ^MemorySegment (.invokeWithArguments f-get-dc (object-array [MemorySegment/NULL]))
        mem-dc    ^MemorySegment (.invokeWithArguments f-comp-dc (object-array [screen-dc]))
        hbitmap   ^MemorySegment (.invokeWithArguments f-comp-bm (object-array [screen-dc (int dw) (int dh)]))
        old-obj   ^MemorySegment (.invokeWithArguments f-sel-obj (object-array [mem-dc hbitmap]))
        _         (.invokeWithArguments f-blt-mode (object-array [mem-dc (int halftone)]))

        ;; BITMAPINFOHEADER (40 bytes) — negative height = top-down BGRA
        bmi       (.allocate arena 40 4)
        _         (do
                    (.set bmi w/C_INT   0  40)
                    (.set bmi w/C_INT   4  dw)
                    (.set bmi w/C_INT   8  (- dh))
                    (.set bmi w/C_SHORT 12 (short 1))
                    (.set bmi w/C_SHORT 14 (short 32))
                    (.set bmi w/C_INT   16 0))
        bgra-size (* dw dh 4)
        bgra-seg  (.allocate arena bgra-size 4)
        bgra-arr  (byte-array bgra-size)
        nv12-arr  (byte-array (quot (* dw dh 3) 2))]
    {:src-w     src-w
     :src-h     src-h
     :dst-w     dw
     :dst-h     dh
     :screen-dc screen-dc
     :mem-dc    mem-dc
     :hbitmap   hbitmap
     :old-obj   old-obj
     :bmi       bmi
     :bgra-seg  bgra-seg
     :bgra-arr  bgra-arr
     :nv12-arr  nv12-arr
     :fns       {:stretch f-stretch
                 :dibits  f-dibits
                 :sel-obj f-sel-obj
                 :del-obj f-del-obj
                 :del-dc  f-del-dc
                 :rel-dc  f-rel-dc}}))

(defn capture-nv12!
  "Capture the current Windows desktop screen into an NV12 byte[] frame."
  ^bytes [{:keys [src-w src-h dst-w dst-h screen-dc mem-dc hbitmap bmi
                  ^MemorySegment bgra-seg ^bytes bgra-arr ^bytes nv12-arr fns]}]
  (.invokeWithArguments ^MethodHandle (:stretch fns)
                        (object-array [mem-dc (int 0) (int 0) (int dst-w) (int dst-h)
                                       screen-dc (int 0) (int 0) (int src-w) (int src-h) (int srccopy)]))
  (.invokeWithArguments ^MethodHandle (:dibits fns)
                        (object-array [mem-dc hbitmap (int 0) (int dst-h) bgra-seg bmi (int dib-rgb-colors)]))
  (MemorySegment/copy bgra-seg w/C_BYTE 0 bgra-arr 0 (alength bgra-arr))
  (bgra->nv12! bgra-arr dst-w dst-h nv12-arr))

(defn destroy-screen-capturer!
  [{:keys [screen-dc mem-dc hbitmap old-obj fns]}]
  (try
    (.invokeWithArguments ^MethodHandle (:sel-obj fns) (object-array [mem-dc old-obj]))
    (.invokeWithArguments ^MethodHandle (:del-obj fns) (object-array [hbitmap]))
    (.invokeWithArguments ^MethodHandle (:del-dc fns)  (object-array [mem-dc]))
    (.invokeWithArguments ^MethodHandle (:rel-dc fns)  (object-array [MemorySegment/NULL screen-dc]))
    (catch Exception _ nil)))
