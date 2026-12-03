(ns srs.rtc.stun
  "Pure Clojure STUN (RFC 5389) + ICE-Lite codec for WebRTC connectivity checks.
   Parses STUN Binding Requests (0x0001) and builds authenticated Binding Success
   Responses (0x0101) with XOR-MAPPED-ADDRESS, MESSAGE-INTEGRITY (HMAC-SHA1),
   and FINGERPRINT (CRC32 XOR 0x5354554E)."
  (:import [java.net Inet4Address InetAddress]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.charset StandardCharsets]
           [java.util.zip CRC32]
           [javax.crypto Mac]
           [javax.crypto.spec SecretKeySpec]))

(set! *warn-on-reflection* true)

(def ^:const magic-cookie          0x2112A442)
(def ^:const msg-binding-request   0x0001)
(def ^:const msg-binding-response  0x0101)
(def ^:const attr-username         0x0006)
(def ^:const attr-message-integ    0x0008)
(def ^:const attr-xor-mapped-addr  0x0020)
(def ^:const attr-fingerprint      0x8028)
(def ^:const fingerprint-xor       0x5354554E)

(defn stun-packet?
  "Per RFC 5764 / RFC 7983 demux: first byte in 0..3 and magic cookie 0x2112A442 at bytes 4..7."
  [^bytes buf ^long len]
  (and (>= len 20)
       (let [b0 (bit-and 0xFF (long (aget buf 0)))]
         (and (<= b0 3)
              (= (bit-and 0xFF (long (aget buf 4))) 0x21)
              (= (bit-and 0xFF (long (aget buf 5))) 0x12)
              (= (bit-and 0xFF (long (aget buf 6))) 0xA4)
              (= (bit-and 0xFF (long (aget buf 7))) 0x42)))))

(defn parse-stun
  "Parse a STUN packet into {:msg-type :txn-id (12 bytes) :username}."
  [^bytes buf ^long len]
  (when (stun-packet? buf len)
    (let [bb       (doto (ByteBuffer/wrap buf 0 (int len)) (.order ByteOrder/BIG_ENDIAN))
          msg-type (bit-and 0xFFFF (.getShort bb))
          msg-len  (bit-and 0xFFFF (.getShort bb))
          _cookie  (.getInt bb)
          txn-id   (byte-array 12)
          _        (.get bb txn-id)
          end      (min len (+ 20 msg-len))
          attrs    (loop [off 20 acc {}]
                     (if (> (+ off 4) end)
                       acc
                       (let [atype (bit-and 0xFFFF (.getShort bb (int off)))
                             alen  (bit-and 0xFFFF (.getShort bb (int (+ off 2))))
                             val-s (+ off 4)
                             pad   (bit-and (+ alen 3) (bit-not 3))]
                         (if (> (+ val-s alen) end)
                           acc
                           (if (= atype attr-username)
                             (recur (+ val-s pad)
                                    (assoc acc :username (String. buf (int val-s) (int alen) StandardCharsets/UTF_8)))
                             (recur (+ val-s pad) acc))))))]
      (assoc attrs :msg-type msg-type :txn-id txn-id))))

(defn- hmac-sha1
  ^bytes [^bytes key-bytes ^bytes data ^long len]
  (let [mac (Mac/getInstance "HmacSHA1")]
    (.init mac (SecretKeySpec. key-bytes "HmacSHA1"))
    (.update mac data 0 (int len))
    (.doFinal mac)))

(defn- crc32-u32
  ^long [^bytes data ^long len]
  (let [c (CRC32.)]
    (.update c data 0 (int len))
    (.getValue c)))

(defn build-binding-response
  "Build a STUN Binding Success Response (0x0101) with XOR-MAPPED-ADDRESS,
   MESSAGE-INTEGRITY (signed with `ice-pwd`), and FINGERPRINT."
  ^bytes [^bytes txn-id ^InetAddress peer-addr ^long peer-port ^String ice-pwd]
  (let [ip-bytes  (if (instance? Inet4Address peer-addr)
                    (.getAddress peer-addr)
                    (byte-array [127 0 0 1]))
        ;; Attrs: XOR-MAPPED-ADDRESS (12B) + MESSAGE-INTEGRITY (24B) + FINGERPRINT (8B) = 44B
        ;; Total = 20 + 44 = 64 bytes
        buf       (byte-array 64)
        bb        (doto (ByteBuffer/wrap buf) (.order ByteOrder/BIG_ENDIAN))
        xport     (bit-xor (bit-and 0xFFFF peer-port) (unsigned-bit-shift-right magic-cookie 16))
        cookie-b  (byte-array [0x21 0x12 (unchecked-byte 0xA4) 0x42])]
    ;; Header (initially length = 12 + 24 = 36 for MESSAGE-INTEGRITY calculation)
    (.putShort bb (short msg-binding-response))
    (.putShort bb (short 36))
    (.putInt bb magic-cookie)
    (.put bb txn-id 0 12)
    ;; Attr 1: XOR-MAPPED-ADDRESS (type 0x0020, len 8)
    (.putShort bb (short attr-xor-mapped-addr))
    (.putShort bb (short 8))
    (.put bb (byte 0))
    (.put bb (byte 1)) ;; IPv4
    (.putShort bb (unchecked-short xport))
    (dotimes [i 4]
      (.put bb (unchecked-byte (bit-xor (aget ip-bytes i) (aget cookie-b i)))))
    ;; Attr 2: MESSAGE-INTEGRITY (type 0x0008, len 20)
    (let [hmac (hmac-sha1 (.getBytes ice-pwd StandardCharsets/UTF_8) buf 32)]
      (.putShort bb (unchecked-short attr-message-integ))
      (.putShort bb (short 20))
      (.put bb hmac 0 20))
    ;; Update length to full 44 bytes (including FINGERPRINT) before computing CRC32
    (.putShort bb 2 (short 44))
    ;; Attr 3: FINGERPRINT (type 0x8028, len 4)
    (let [fp (bit-xor (crc32-u32 buf 56) fingerprint-xor)]
      (.putShort bb (unchecked-short attr-fingerprint))
      (.putShort bb (short 4))
      (.putInt bb (unchecked-int fp)))
    buf))
