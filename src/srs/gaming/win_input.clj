(ns srs.gaming.win-input
  "100% Pure Clojure + Java 21 FFM Windows OS-level Input Injector (user32.dll SendInput).
   Zero C wrapper DLLs! Injects:
     - Relative Mouse Movement (FPS / Pointer Lock)
     - Absolute Mouse Movement (0..65535 normalized virtual desktop)
     - Mouse Buttons (Left, Middle, Right, X1, X2) & Scroll Wheel
     - Hardware ScanCode Keyboard Press/Release (DirectInput / RawInput game-compatible!)"
  (:require [srs.player.win32 :as w])
  (:import [java.lang.foreign Arena FunctionDescriptor MemoryLayout MemorySegment SymbolLookup]
           [java.lang.invoke MethodHandle]))

(set! *warn-on-reflection* true)

;; Windows x64 sizeof(INPUT) = 40 bytes:
;;   offset 0:  DWORD type (0=INPUT_MOUSE, 1=INPUT_KEYBOARD)
;;   offset 4:  4 bytes padding (8-byte alignment for union containing ULONG_PTR)
;;   MOUSEINPUT at offset 8:
;;     8:  LONG  dx
;;     12: LONG  dy
;;     16: DWORD mouseData
;;     20: DWORD dwFlags
;;     24: DWORD time
;;     32: ULONG_PTR dwExtraInfo
;;   KEYBDINPUT at offset 8:
;;     8:  WORD  wVk
;;     10: WORD  wScan
;;     12: DWORD dwFlags
;;     16: DWORD time
;;     24: ULONG_PTR dwExtraInfo
(def ^:const sizeof-input         40)
(def ^:const input-mouse          0)
(def ^:const input-keyboard       1)

(def ^:const mouseeventf-move       0x0001)
(def ^:const mouseeventf-leftdown   0x0002)
(def ^:const mouseeventf-leftup     0x0004)
(def ^:const mouseeventf-rightdown  0x0008)
(def ^:const mouseeventf-rightup    0x0010)
(def ^:const mouseeventf-middledown 0x0020)
(def ^:const mouseeventf-middleup   0x0040)
(def ^:const mouseeventf-xdown      0x0080)
(def ^:const mouseeventf-xup        0x0100)
(def ^:const mouseeventf-wheel      0x0800)
(def ^:const mouseeventf-absolute   0x8000)

(def ^:const keyeventf-extendedkey  0x0001)
(def ^:const keyeventf-keyup        0x0002)
(def ^:const keyeventf-scancode     0x0008)

(defn create-injector
  "Create a Windows SendInput injector backed by Java 21 FFM.
   Pass {:dry-run? true} in tests to build structs without moving the real OS cursor."
  ([^Arena arena] (create-injector arena {}))
  ([^Arena arena {:keys [dry-run?] :or {dry-run? false}}]
   (let [user32     (when-not dry-run?
                      (SymbolLookup/libraryLookup "user32.dll" arena))
         f-send     (when user32
                      (w/lookup-fn user32 "SendInput"
                                   (FunctionDescriptor/of w/C_INT
                                                          (into-array MemoryLayout [w/C_INT w/C_PTR w/C_INT]))))
         buf        (.allocate arena sizeof-input 8)]
     {:dry-run?   (boolean dry-run?)
      :f-send     f-send
      :buf        buf
      :lock       (Object.)
      :stats      (atom {:mouse-rel 0 :mouse-abs 0 :mouse-btn 0 :mouse-scroll 0 :key 0})})))

(defn- dispatch-input!
  ^long [{:keys [dry-run? ^MethodHandle f-send ^MemorySegment buf]}]
  (if dry-run?
    1
    (long (int (.invokeWithArguments f-send (object-array [(int 1) buf (int sizeof-input)]))))))

(defn inject-event!
  "Inject a decoded cloud gaming input event (:mouse-rel, :mouse-abs, :mouse-button, :mouse-scroll, :key).
   Returns 1 on success, 0 if ignored/unhandled."
  [{:keys [^MemorySegment buf lock stats] :as inj} {:keys [type] :as ev}]
  (locking lock
    (.fill buf (byte 0))
    (case type
      :mouse-rel
      (do
        (.set buf w/C_INT 0  (int input-mouse))
        (.set buf w/C_INT 8  (int (or (:dx ev) 0)))
        (.set buf w/C_INT 12 (int (or (:dy ev) 0)))
        (.set buf w/C_INT 20 (int mouseeventf-move))
        (swap! stats update :mouse-rel inc)
        (dispatch-input! inj))

      :mouse-abs
      (do
        (.set buf w/C_INT 0  (int input-mouse))
        (.set buf w/C_INT 8  (int (or (:x ev) 0)))
        (.set buf w/C_INT 12 (int (or (:y ev) 0)))
        (.set buf w/C_INT 20 (int (bit-or mouseeventf-move mouseeventf-absolute)))
        (swap! stats update :mouse-abs inc)
        (dispatch-input! inj))

      :mouse-button
      (let [btn   (int (or (:button ev) 1))
            down? (boolean (:down? ev))
            [flags mdata]
            (case btn
              1 [(if down? mouseeventf-leftdown mouseeventf-leftup) 0]
              2 [(if down? mouseeventf-middledown mouseeventf-middleup) 0]
              3 [(if down? mouseeventf-rightdown mouseeventf-rightup) 0]
              4 [(if down? mouseeventf-xdown mouseeventf-xup) 1]
              5 [(if down? mouseeventf-xdown mouseeventf-xup) 2]
              [0 0])]
        (if (zero? flags)
          0
          (do
            (.set buf w/C_INT 0  (int input-mouse))
            (.set buf w/C_INT 16 (int mdata))
            (.set buf w/C_INT 20 (int flags))
            (swap! stats update :mouse-btn inc)
            (dispatch-input! inj))))

      :mouse-scroll
      (do
        (.set buf w/C_INT 0  (int input-mouse))
        (.set buf w/C_INT 16 (int (or (:delta ev) 0)))
        (.set buf w/C_INT 20 (int mouseeventf-wheel))
        (swap! stats update :mouse-scroll inc)
        (dispatch-input! inj))

      :key
      (let [sc    (int (or (:scancode ev) 0))
            down? (boolean (:down? ev))
            ext?  (boolean (:extended? ev))
            flags (bit-or keyeventf-scancode
                          (if down? 0 keyeventf-keyup)
                          (if ext? keyeventf-extendedkey 0))]
        (if (zero? sc)
          0
          (do
            (.set buf w/C_INT 0    (int input-keyboard))
            (.set buf w/C_SHORT 8  (short 0))     ;; wVk = 0 when using KEYEVENTF_SCANCODE
            (.set buf w/C_SHORT 10 (short sc))    ;; hardware scan code
            (.set buf w/C_INT 12   (int flags))
            (swap! stats update :key inc)
            (dispatch-input! inj))))

      0)))
