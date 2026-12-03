(ns srs.gaming.protocol
  "Moonlight-inspired ultra-compact binary Cloud Gaming Input & Control Protocol.
   All multi-byte integers are Big-Endian (network byte order).

   Packet Format:
     Byte 0: Magic = 0x4D ('M')
     Byte 1: Packet Type
       0x01 MOUSE_MOVE_REL  [dx:int16, dy:int16]                       (6 bytes)
       0x02 MOUSE_MOVE_ABS  [x:uint16 (0..65535), y:uint16 (0..65535)] (6 bytes)
       0x03 MOUSE_BUTTON    [button:uint8 (1=L,2=M,3=R,4=X1,5=X2), down?:uint8] (4 bytes)
       0x04 MOUSE_SCROLL    [delta:int16 (120 per notch)]              (4 bytes)
       0x05 KEY_EVENT       [scancode:uint16, flags:uint8 (b0=down, b1=ext)]    (5 bytes)
       0x10 PING            [client_ts_ms:int64]                       (10 bytes)
       0x11 PONG            [client_ts_ms:int64]                       (10 bytes)
       0x12 IDR_REQUEST     []                                         (2 bytes)
       0x13 SET_BITRATE     [bitrate_kbps:uint32]                      (6 bytes)"
  (:import [java.nio ByteBuffer ByteOrder]))

(set! *warn-on-reflection* true)

(def ^:const magic-byte      0x4D)
(def ^:const pkt-mouse-rel   0x01)
(def ^:const pkt-mouse-abs   0x02)
(def ^:const pkt-mouse-btn   0x03)
(def ^:const pkt-mouse-wheel 0x04)
(def ^:const pkt-key         0x05)
(def ^:const pkt-ping        0x10)
(def ^:const pkt-pong        0x11)
(def ^:const pkt-idr-req     0x12)
(def ^:const pkt-set-bitrate 0x13)

(defn- bb-alloc ^ByteBuffer [size ptype]
  (let [bb (.order (ByteBuffer/allocate (int size)) ByteOrder/BIG_ENDIAN)]
    (.put bb (unchecked-byte magic-byte))
    (.put bb (unchecked-byte ptype))
    bb))

(defn encode-packet
  "Encode a cloud gaming event map into a compact binary byte[]."
  ^bytes [{:keys [type] :as ev}]
  (case type
    :mouse-rel
    (let [bb (bb-alloc 6 pkt-mouse-rel)]
      (.putShort bb (short (max -32768 (min 32767 (long (or (:dx ev) 0))))))
      (.putShort bb (short (max -32768 (min 32767 (long (or (:dy ev) 0))))))
      (.array bb))

    :mouse-abs
    (let [bb (bb-alloc 6 pkt-mouse-abs)]
      (.putShort bb (unchecked-short (max 0 (min 65535 (long (or (:x ev) 0))))))
      (.putShort bb (unchecked-short (max 0 (min 65535 (long (or (:y ev) 0))))))
      (.array bb))

    :mouse-button
    (let [bb (bb-alloc 4 pkt-mouse-btn)]
      (.put bb (unchecked-byte (long (or (:button ev) 1))))
      (.put bb (byte (if (:down? ev) 1 0)))
      (.array bb))

    :mouse-scroll
    (let [bb (bb-alloc 4 pkt-mouse-wheel)]
      (.putShort bb (short (max -32768 (min 32767 (long (or (:delta ev) 0))))))
      (.array bb))

    :key
    (let [bb    (bb-alloc 5 pkt-key)
          flags (bit-or (if (:down? ev) 1 0)
                        (if (:extended? ev) 2 0))]
      (.putShort bb (unchecked-short (long (or (:scancode ev) 0))))
      (.put bb (unchecked-byte flags))
      (.array bb))

    :ping
    (let [bb (bb-alloc 10 pkt-ping)]
      (.putLong bb (long (or (:ts ev) 0)))
      (.array bb))

    :pong
    (let [bb (bb-alloc 10 pkt-pong)]
      (.putLong bb (long (or (:ts ev) 0)))
      (.array bb))

    :idr-request
    (.array (bb-alloc 2 pkt-idr-req))

    :set-bitrate
    (let [bb (bb-alloc 6 pkt-set-bitrate)]
      (.putInt bb (unchecked-int (long (or (:kbps ev) 2000))))
      (.array bb))

    (throw (ex-info (str "Unknown cloud gaming packet type: " type) {:event ev}))))

(defn decode-packet
  "Decode a compact binary byte[] into a cloud gaming event map, or nil if invalid."
  [^bytes bs]
  (when (and bs (>= (alength bs) 2)
             (= magic-byte (bit-and (aget bs 0) 0xFF)))
    (let [bb    (.order (ByteBuffer/wrap bs) ByteOrder/BIG_ENDIAN)
          _     (.get bb)
          ptype (bit-and (.get bb) 0xFF)
          len   (alength bs)]
      (case ptype
        0x01 (when (>= len 6)
               {:type :mouse-rel
                :dx   (int (.getShort bb))
                :dy   (int (.getShort bb))})
        0x02 (when (>= len 6)
               {:type :mouse-abs
                :x    (bit-and (int (.getShort bb)) 0xFFFF)
                :y    (bit-and (int (.getShort bb)) 0xFFFF)})
        0x03 (when (>= len 4)
               {:type   :mouse-button
                :button (bit-and (int (.get bb)) 0xFF)
                :down?  (not (zero? (.get bb)))})
        0x04 (when (>= len 4)
               {:type  :mouse-scroll
                :delta (int (.getShort bb))})
        0x05 (when (>= len 5)
               (let [sc    (bit-and (int (.getShort bb)) 0xFFFF)
                     flags (bit-and (int (.get bb)) 0xFF)]
                 {:type      :key
                  :scancode  sc
                  :down?     (not (zero? (bit-and flags 1)))
                  :extended? (not (zero? (bit-and flags 2)))}))
        0x10 (when (>= len 10)
               {:type :ping
                :ts   (.getLong bb)})
        0x11 (when (>= len 10)
               {:type :pong
                :ts   (.getLong bb)})
        0x12 {:type :idr-request}
        0x13 (when (>= len 6)
               {:type :set-bitrate
                :kbps (bit-and (long (.getInt bb)) 0xFFFFFFFF)})
        nil))))
