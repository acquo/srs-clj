(ns srs.srt.protocol
  "Pure Clojure SRT v1.5 (Secure Reliable Transport) wire packet codec.
   Implements SRT Data & Control packets, v5 Induction/Conclusion Handshake with
   HSREQ/HSRSP and StreamID (32-bit word byte-swapped per SRT spec), ACK, ACKACK,
   NAK, Keepalive, Shutdown, and SRS-compatible StreamID parsing."
  (:require [clojure.string :as str])
  (:import [java.nio ByteBuffer ByteOrder]
           [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

;; SRT Control Packet Types (15-bit)
(def ^:const ctrl-handshake 0x0000)
(def ^:const ctrl-keepalive 0x0001)
(def ^:const ctrl-ack       0x0002)
(def ^:const ctrl-nak       0x0003)
(def ^:const ctrl-shutdown  0x0005)
(def ^:const ctrl-ackack    0x0006)

;; Handshake Types
(def ^:const hs-type-induction  1)
(def ^:const hs-type-conclusion -1)

;; Handshake Extension Types
(def ^:const hs-ext-hsreq 1)
(def ^:const hs-ext-hsrsp 2)
(def ^:const hs-ext-sid   5)

;; SRT v1.5.0 = 0x010500, standard live flags:
;; TSBPDSND(0x01) | TSBPDRCV(0x02) | CRYPT(0x04) | TLPKTDROP(0x08) | PERIODICNAK(0x10) | REXMITFLG(0x20) = 0x3F
(def ^:const srt-version-1-5-0 0x00010500)
(def ^:const srt-live-flags    0x0000003F)
(def ^:const srt-magic-code    0x4A17)
(def ^:const default-mtu       1500)
(def ^:const default-flow-win  8192)
(def ^:const default-latency   120)

;; ---------------------------------------------------------------------------
;; SRT StreamID 32-bit word byte-swap (per SRT spec section 3.2.1.3)
;; ---------------------------------------------------------------------------

(defn sid-encode-bytes
  "Encode UTF-8 StreamID string into 4-byte-padded, per-32-bit-word byte-reversed bytes."
  ^bytes [^String sid]
  (let [raw     (.getBytes sid StandardCharsets/UTF_8)
        n       (alength raw)
        padded  (* 4 (quot (+ n 3) 4))
        out     (byte-array padded)]
    (dotimes [w (quot padded 4)]
      (let [base (* w 4)]
        (dotimes [j 4]
          (let [src-idx (+ base (- 3 j))]
            (aset-byte out (+ base j)
                       (if (< src-idx n) (aget raw src-idx) (byte 0)))))))
    out))

(defn sid-decode-bytes
  "Decode 32-bit-word byte-reversed StreamID extension payload into UTF-8 string (trimming trailing NULs)."
  ^String [^bytes data]
  (let [n   (alength data)
        out (byte-array n)]
    (dotimes [w (quot n 4)]
      (let [base (* w 4)]
        (dotimes [j 4]
          (aset-byte out (+ base j) (aget data (+ base (- 3 j)))))))
    (let [end (loop [i (dec n)]
                (if (and (>= i 0) (zero? (aget out i)))
                  (recur (dec i))
                  (inc i)))]
      (String. out (int 0) (int (max 0 end)) StandardCharsets/UTF_8))))

(defn parse-stream-id
  "Parse SRS-compatible SRT StreamID such as '#!::r=live/livestream,m=publish' or 'live/livestream'.
   Returns {:app :name :stream-key :mode (:publish | :play) :raw}."
  [^String sid]
  (let [s (str/trim (or sid ""))]
    (if (str/starts-with? s "#!::")
      (let [kvs  (into {}
                       (for [part (str/split (subs s 4) #",")
                             :let [[k v] (str/split part #"=" 2)]
                             :when (and k v)]
                         [(str/trim k) (str/trim v)]))
            r    (str/replace (or (get kvs "r") "live/livestream") #"^/" "")
            [app nm] (let [ps (str/split r #"/" 2)]
                       (if (= 2 (count ps)) ps ["live" (first ps)]))
            mode (if (= "publish" (str/lower-case (or (get kvs "m") "request")))
                   :publish
                   :play)]
        {:app app :name nm :stream-key (str "/" app "/" nm) :mode mode :raw s})
      (let [clean    (str/replace s #"^/" "")
            [app nm] (let [ps (str/split clean #"/" 2)]
                       (cond
                         (str/blank? clean) ["live" "livestream"]
                         (= 2 (count ps))   ps
                         :else              ["live" (first ps)]))]
        {:app app :name nm :stream-key (str "/" app "/" nm) :mode :play :raw s}))))

(defn parse-srt-url
  "Parse srt://host:port?streamid=#!::r=live/test,m=publish&latency=120."
  [^String url]
  (when-not (str/starts-with? url "srt://")
    (throw (ex-info "Invalid SRT URL (must start with srt://)" {:url url})))
  (let [rest-s   (subs url 6)
        [hp qs]  (str/split rest-s #"\?" 2)
        [host p] (str/split hp #":" 2)
        params   (into {}
                       (when qs
                         (for [kv (str/split qs #"&")
                               :let [[k v] (str/split kv #"=" 2)]
                               :when (and k v)]
                           [k (java.net.URLDecoder/decode ^String v "UTF-8")])))]
    {:host     (if (str/blank? host) "127.0.0.1" host)
     :port     (if p (Integer/parseInt p) 10080)
     :streamid (or (get params "streamid") "#!::r=live/srt,m=publish")
     :latency  (if-let [l (get params "latency")] (Integer/parseInt l) default-latency)}))

;; ---------------------------------------------------------------------------
;; Packet Decoding (Data & Control)
;; ---------------------------------------------------------------------------

(defn- parse-hs-extensions
  [^ByteBuffer bb]
  (loop [exts {}]
    (if (< (.remaining bb) 4)
      exts
      (let [ext-type (bit-and 0xFFFF (.getShort bb))
            ext-wlen (bit-and 0xFFFF (.getShort bb))
            byte-len (* 4 ext-wlen)]
        (if (< (.remaining bb) byte-len)
          exts
          (let [buf (byte-array byte-len)]
            (.get bb buf)
            (cond
              (or (= ext-type hs-ext-hsreq) (= ext-type hs-ext-hsrsp))
              (if (>= byte-len 12)
                (let [eb (ByteBuffer/wrap buf)
                      ver (.getInt eb)
                      flg (.getInt eb)
                      lat (.getInt eb)
                      rcv-lat (bit-and 0xFFFF (unsigned-bit-shift-right lat 16))
                      snd-lat (bit-and 0xFFFF lat)]
                  (recur (assoc exts (if (= ext-type hs-ext-hsreq) :hsreq :hsrsp)
                                {:srt-version ver :flags flg :rcv-latency rcv-lat :snd-latency snd-lat})))
                (recur exts))

              (= ext-type hs-ext-sid)
              (recur (assoc exts :stream-id (sid-decode-bytes buf)))

              :else
              (recur exts))))))))

(defn decode-packet
  "Decode a raw UDP datagram into a structured SRT packet map."
  [^bytes buf ^long len]
  (when (>= len 16)
    (let [bb (doto (ByteBuffer/wrap buf 0 (int len)) (.order ByteOrder/BIG_ENDIAN))
          w0 (.getInt bb)
          w1 (.getInt bb)
          ts (bit-and 0xFFFFFFFF (long (.getInt bb)))
          dst-id (.getInt bb)
          ctrl? (not= 0 (bit-and w0 (unchecked-int 0x80000000)))]
      (if-not ctrl?
        ;; Data packet
        (let [plen (- len 16)
              payload (byte-array plen)]
          (.get bb payload)
          {:kind        :data
           :seq         (bit-and w0 0x7FFFFFFF)
           :pp          (bit-and 0x3 (unsigned-bit-shift-right w1 30))
           :order?      (not= 0 (bit-and w1 0x20000000))
           :kk          (bit-and 0x3 (unsigned-bit-shift-right w1 27))
           :rexmit?     (not= 0 (bit-and w1 0x04000000))
           :msg-no      (bit-and w1 0x03FFFFFF)
           :timestamp   ts
           :dest-sockid dst-id
           :payload     payload})
        ;; Control packet
        (let [ctype   (bit-and 0x7FFF (unsigned-bit-shift-right w0 16))
              subtype (bit-and 0xFFFF w0)
              base    {:kind        :control
                       :ctrl-type   ctype
                       :subtype     subtype
                       :type-info   w1
                       :timestamp   ts
                       :dest-sockid dst-id}]
          (cond
            (and (= ctype ctrl-handshake) (>= (.remaining bb) 48))
            (let [ver        (.getInt bb)
                  enc-ext    (.getInt bb)
                  enc-field  (bit-and 0xFFFF (unsigned-bit-shift-right enc-ext 16))
                  ext-field  (bit-and 0xFFFF enc-ext)
                  init-seq   (bit-and 0x7FFFFFFF (.getInt bb))
                  mtu        (.getInt bb)
                  flow-win   (.getInt bb)
                  hs-type    (.getInt bb)
                  src-sockid (.getInt bb)
                  syn-cookie (.getInt bb)
                  peer-ip    (byte-array 16)
                  _          (.get bb peer-ip)
                  exts       (parse-hs-extensions bb)]
              (assoc base
                     :version ver :enc-field enc-field :ext-field ext-field
                     :init-seq init-seq :mtu mtu :flow-win flow-win
                     :hs-type hs-type :src-sockid src-sockid :syn-cookie syn-cookie
                     :peer-ip peer-ip :extensions exts))

            (and (= ctype ctrl-ack) (>= (.remaining bb) 4))
            (let [ack-seq (bit-and 0x7FFFFFFF (.getInt bb))
                  rtt-us  (when (>= (.remaining bb) 4) (.getInt bb))
                  rtt-var (when (>= (.remaining bb) 4) (.getInt bb))]
              (assoc base :ack-seq ack-seq :rtt-us rtt-us :rtt-var-us rtt-var))

            (= ctype ctrl-nak)
            (let [losses (loop [acc []]
                           (if (< (.remaining bb) 4)
                             acc
                             (let [v (.getInt bb)]
                               (if (not= 0 (bit-and v (unchecked-int 0x80000000)))
                                 (if (>= (.remaining bb) 4)
                                   (let [lo (bit-and 0x7FFFFFFF v)
                                         hi (bit-and 0x7FFFFFFF (.getInt bb))]
                                     (recur (into acc (range lo (inc hi)))))
                                   acc)
                                 (recur (conj acc (bit-and 0x7FFFFFFF v)))))))]
              (assoc base :losses losses))

            :else base))))))

;; ---------------------------------------------------------------------------
;; Packet Encoding (Data & Control)
;; ---------------------------------------------------------------------------

(defn encode-data-packet
  ^bytes [{:keys [seq msg-no rexmit? timestamp dest-sockid ^bytes payload]}]
  (let [plen (alength payload)
        buf  (byte-array (+ 16 plen))
        bb   (doto (ByteBuffer/wrap buf) (.order ByteOrder/BIG_ENDIAN))
        w0   (bit-and 0x7FFFFFFF (int seq))
        ;; PP=11 (solo packet), O=0, KK=00, R=rexmit?, 26-bit msg-no
        w1   (unchecked-int (bit-or (unchecked-int 0xC0000000)
                                    (if rexmit? 0x04000000 0)
                                    (bit-and 0x03FFFFFF (int msg-no))))]
    (.putInt bb w0)
    (.putInt bb w1)
    (.putInt bb (unchecked-int (long timestamp)))
    (.putInt bb (unchecked-int (long dest-sockid)))
    (.put bb payload)
    buf))

(defn encode-handshake
  "Encode an SRT v5 Induction or Conclusion handshake packet."
  ^bytes [{:keys [version ext-field init-seq mtu flow-win hs-type src-sockid syn-cookie
                  dest-sockid timestamp hs-ext-type latency stream-id]
           :or   {mtu default-mtu flow-win default-flow-win latency default-latency
                  dest-sockid 0 timestamp 0 syn-cookie 0}}]
  (let [has-hs?   (some? hs-ext-type)
        sid-bytes (when (and stream-id (not (str/blank? stream-id))) (sid-encode-bytes stream-id))
        ext-len   (+ (if has-hs? 16 0)
                     (if sid-bytes (+ 4 (alength ^bytes sid-bytes)) 0))
        buf       (byte-array (+ 16 48 ext-len))
        bb        (doto (ByteBuffer/wrap buf) (.order ByteOrder/BIG_ENDIAN))]
    ;; 16-byte Control Header
    (.putInt bb (unchecked-int (bit-or (unchecked-int 0x80000000) (bit-shift-left ctrl-handshake 16))))
    (.putInt bb 0)
    (.putInt bb (unchecked-int (long timestamp)))
    (.putInt bb (unchecked-int (long dest-sockid)))
    ;; 48-byte Handshake CIF
    (.putInt bb (int version))
    (.putInt bb (bit-and 0xFFFF (int ext-field)))
    (.putInt bb (bit-and 0x7FFFFFFF (int init-seq)))
    (.putInt bb (int mtu))
    (.putInt bb (int flow-win))
    (.putInt bb (int hs-type))
    (.putInt bb (unchecked-int (long src-sockid)))
    (.putInt bb (unchecked-int (long syn-cookie)))
    ;; 16-byte Peer IP (127.0.0.1 in first 4 bytes)
    (.put bb (byte-array [127 0 0 1 0 0 0 0 0 0 0 0 0 0 0 0]))
    ;; Optional HSREQ / HSRSP Extension (16 bytes total)
    (when has-hs?
      (.putShort bb (short hs-ext-type))
      (.putShort bb (short 3)) ;; 3 x 32-bit words = 12 bytes
      (.putInt bb srt-version-1-5-0)
      (.putInt bb srt-live-flags)
      (.putInt bb (bit-or (bit-shift-left (bit-and 0xFFFF (int latency)) 16)
                          (bit-and 0xFFFF (int latency)))))
    ;; Optional StreamID Extension
    (when sid-bytes
      (.putShort bb (short hs-ext-sid))
      (.putShort bb (short (quot (alength ^bytes sid-bytes) 4)))
      (.put bb ^bytes sid-bytes))
    buf))

(defn encode-ack
  ^bytes [{:keys [ack-no ack-seq rtt-us rtt-var-us avail-buf recv-rate link-cap timestamp dest-sockid]
           :or   {rtt-us 1000 rtt-var-us 500 avail-buf 8192 recv-rate 1000 link-cap 100000}}]
  (let [buf (byte-array (+ 16 28))
        bb  (doto (ByteBuffer/wrap buf) (.order ByteOrder/BIG_ENDIAN))]
    (.putInt bb (unchecked-int (bit-or (unchecked-int 0x80000000) (bit-shift-left ctrl-ack 16))))
    (.putInt bb (int ack-no))
    (.putInt bb (unchecked-int (long timestamp)))
    (.putInt bb (unchecked-int (long dest-sockid)))
    (.putInt bb (bit-and 0x7FFFFFFF (int ack-seq)))
    (.putInt bb (int rtt-us))
    (.putInt bb (int rtt-var-us))
    (.putInt bb (int avail-buf))
    (.putInt bb (int recv-rate))
    (.putInt bb (int link-cap))
    (.putInt bb (int (* recv-rate 1316)))
    buf))

(defn encode-ackack
  ^bytes [{:keys [ack-no timestamp dest-sockid]}]
  (let [buf (byte-array 16)
        bb  (doto (ByteBuffer/wrap buf) (.order ByteOrder/BIG_ENDIAN))]
    (.putInt bb (unchecked-int (bit-or (unchecked-int 0x80000000) (bit-shift-left ctrl-ackack 16))))
    (.putInt bb (int ack-no))
    (.putInt bb (unchecked-int (long timestamp)))
    (.putInt bb (unchecked-int (long dest-sockid)))
    buf))

(defn encode-nak
  ^bytes [{:keys [losses timestamp dest-sockid]}]
  (let [cnt (count losses)
        buf (byte-array (+ 16 (* 4 cnt)))
        bb  (doto (ByteBuffer/wrap buf) (.order ByteOrder/BIG_ENDIAN))]
    (.putInt bb (unchecked-int (bit-or (unchecked-int 0x80000000) (bit-shift-left ctrl-nak 16))))
    (.putInt bb 0)
    (.putInt bb (unchecked-int (long timestamp)))
    (.putInt bb (unchecked-int (long dest-sockid)))
    (doseq [s losses]
      (.putInt bb (bit-and 0x7FFFFFFF (int s))))
    buf))

(defn encode-simple-ctrl
  ^bytes [ctrl-type timestamp dest-sockid]
  (let [buf (byte-array 16)
        bb  (doto (ByteBuffer/wrap buf) (.order ByteOrder/BIG_ENDIAN))]
    (.putInt bb (unchecked-int (bit-or (unchecked-int 0x80000000) (bit-shift-left (int ctrl-type) 16))))
    (.putInt bb 0)
    (.putInt bb (unchecked-int (long timestamp)))
    (.putInt bb (unchecked-int (long dest-sockid)))
    buf))
