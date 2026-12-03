(ns srs.moq.wire
  "Pure Clojure RFC 9000 QUIC VarInt & IETF MoQ Transport (draft-ietf-moq-transport-07)
   control message and Subgroup-per-GOP data stream wire codec."
  (:require [clojure.string :as str])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream InputStream OutputStream]
           [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

;; MoQ Transport ALPN & Draft Version
(def ^:const alpn-moq         "moq-00")
(def ^:const moq-version-07   0xFF000007)

;; Control Message Types (draft-ietf-moq-transport-07)
(def ^:const msg-client-setup  0x40)
(def ^:const msg-server-setup  0x41)
(def ^:const msg-subscribe     0x03)
(def ^:const msg-subscribe-ok  0x04)
(def ^:const msg-announce      0x06)
(def ^:const msg-announce-ok   0x07)
(def ^:const msg-unsubscribe   0x0A)

;; Setup Parameter Keys & Roles
(def ^:const param-role        0x00)
(def ^:const role-publisher    0x01)
(def ^:const role-subscriber   0x02)
(def ^:const role-pubsub       0x03)

;; Unidirectional Data Stream Header (Subgroup-per-GOP)
(def ^:const stream-subgroup-hdr 0x04)

;; Object Payload Framing Tag (1 byte prefix inside MoQ object payload for media demux)
(def ^:const obj-kind-video-seq 0x01)
(def ^:const obj-kind-video-kf  0x02)
(def ^:const obj-kind-video-p   0x03)
(def ^:const obj-kind-audio-seq 0x04)
(def ^:const obj-kind-audio     0x05)

;; ---------------------------------------------------------------------------
;; RFC 9000 Section 16 Variable-Length Integer (VarInt) Codec
;; ---------------------------------------------------------------------------

(defn write-varint!
  "Write an unsigned 62-bit integer in RFC 9000 QUIC VarInt format."
  [^OutputStream out ^long v]
  (cond
    (< v 0x40)
    (.write out (int v))

    (< v 0x4000)
    (do
      (.write out (int (bit-or 0x40 (unsigned-bit-shift-right v 8))))
      (.write out (int (bit-and v 0xFF))))

    (< v 0x40000000)
    (do
      (.write out (int (bit-or 0x80 (unsigned-bit-shift-right v 24))))
      (.write out (int (bit-and (unsigned-bit-shift-right v 16) 0xFF)))
      (.write out (int (bit-and (unsigned-bit-shift-right v 8) 0xFF)))
      (.write out (int (bit-and v 0xFF))))

    :else
    (do
      (.write out (int (bit-or 0xC0 (unsigned-bit-shift-right v 56))))
      (.write out (int (bit-and (unsigned-bit-shift-right v 48) 0xFF)))
      (.write out (int (bit-and (unsigned-bit-shift-right v 40) 0xFF)))
      (.write out (int (bit-and (unsigned-bit-shift-right v 32) 0xFF)))
      (.write out (int (bit-and (unsigned-bit-shift-right v 24) 0xFF)))
      (.write out (int (bit-and (unsigned-bit-shift-right v 16) 0xFF)))
      (.write out (int (bit-and (unsigned-bit-shift-right v 8) 0xFF)))
      (.write out (int (bit-and v 0xFF))))))

(defn- read-byte-eof ^long [^InputStream in]
  (.read in))

(defn read-varint!
  "Read an RFC 9000 QUIC VarInt from `in`. Returns nil on clean EOF."
  [^InputStream in]
  (let [b0 (read-byte-eof in)]
    (when (>= b0 0)
      (let [prefix (unsigned-bit-shift-right b0 6)
            n-more (case prefix 0 0 1 1 2 3 3 7)]
        (loop [i 0 acc (long (bit-and b0 0x3F))]
          (if (< i n-more)
            (let [b (read-byte-eof in)]
              (when (>= b 0)
                (recur (inc i) (bit-or (bit-shift-left acc 8) b))))
            acc))))))

(defn- read-exact!
  ^bytes [^InputStream in ^long n]
  (let [buf (byte-array n)]
    (loop [off 0]
      (if (>= off n)
        buf
        (let [r (.read in buf (int off) (int (- n off)))]
          (if (neg? r)
            nil
            (recur (+ off r))))))))

(defn write-bytes!
  [^OutputStream out ^bytes b]
  (write-varint! out (alength b))
  (when (pos? (alength b))
    (.write out b 0 (alength b))))

(defn read-bytes!
  ^bytes [^InputStream in]
  (when-let [len (read-varint! in)]
    (if (zero? (long len))
      (byte-array 0)
      (read-exact! in (long len)))))

(defn write-string! [^OutputStream out ^String s]
  (write-bytes! out (.getBytes s StandardCharsets/UTF_8)))

(defn read-string! ^String [^InputStream in]
  (when-let [b (read-bytes! in)]
    (String. b StandardCharsets/UTF_8)))

(defn write-tuple! [^OutputStream out parts]
  (write-varint! out (count parts))
  (doseq [^String p parts]
    (write-string! out p)))

(defn read-tuple! [^InputStream in]
  (when-let [cnt (read-varint! in)]
    (loop [i 0 acc []]
      (if (< i (long cnt))
        (if-let [s (read-string! in)]
          (recur (inc i) (conj acc s))
          nil)
        acc))))

;; ---------------------------------------------------------------------------
;; MoQ Control Messages (framed as [type varint][length varint][body])
;; ---------------------------------------------------------------------------

(defn- wrap-ctrl! [^OutputStream out ^long msg-type body-fn]
  (let [bos (ByteArrayOutputStream.)]
    (body-fn bos)
    (let [body (.toByteArray bos)]
      (write-varint! out msg-type)
      (write-varint! out (alength body))
      (.write out body 0 (alength body))
      (.flush out))))

(defn write-client-setup!
  [^OutputStream out role]
  (wrap-ctrl! out msg-client-setup
              (fn [b]
                (write-varint! b 1)              ;; 1 supported version
                (write-varint! b moq-version-07)
                (write-varint! b 1)              ;; 1 param (role)
                (write-varint! b param-role)
                (let [pb (ByteArrayOutputStream.)]
                  (write-varint! pb (long role))
                  (write-bytes! b (.toByteArray pb))))))

(defn write-server-setup!
  [^OutputStream out role]
  (wrap-ctrl! out msg-server-setup
              (fn [b]
                (write-varint! b moq-version-07)
                (write-varint! b 1)
                (write-varint! b param-role)
                (let [pb (ByteArrayOutputStream.)]
                  (write-varint! pb (long role))
                  (write-bytes! b (.toByteArray pb))))))

(defn write-announce!
  [^OutputStream out ns-tuple]
  (wrap-ctrl! out msg-announce
              (fn [b]
                (write-tuple! b ns-tuple)
                (write-varint! b 0))))

(defn write-announce-ok!
  [^OutputStream out ns-tuple]
  (wrap-ctrl! out msg-announce-ok
              (fn [b]
                (write-tuple! b ns-tuple))))

(defn write-subscribe!
  [^OutputStream out {:keys [sub-id track-alias ns-tuple track-name] :or {sub-id 0 track-alias 1}}]
  (wrap-ctrl! out msg-subscribe
              (fn [^OutputStream b]
                (write-varint! b (long sub-id))
                (write-varint! b (long track-alias))
                (write-tuple! b ns-tuple)
                (write-string! b track-name)
                (.write b (int 128)) ;; subscriber priority
                (.write b (int 2))   ;; group order: ascending
                (write-varint! b 1)  ;; filter: latest group
                (write-varint! b 0))))

(defn write-subscribe-ok!
  [^OutputStream out sub-id]
  (wrap-ctrl! out msg-subscribe-ok
              (fn [^OutputStream b]
                (write-varint! b (long sub-id))
                (write-varint! b 0) ;; expires=0 (live)
                (.write b (int 2))  ;; group order
                (.write b (int 0))  ;; content-exists=0
                (write-varint! b 0))))

(defn read-ctrl-msg!
  "Read one framed MoQ control message from `in`. Returns map or nil on EOF."
  [^InputStream in]
  (when-let [mtype (read-varint! in)]
    (when-let [mlen (read-varint! in)]
      (when-let [body (read-exact! in (long mlen))]
        (let [bi (ByteArrayInputStream. body)
              mt (long mtype)]
          (cond
            (= mt msg-client-setup)
            (let [vcnt (long (or (read-varint! bi) 0))
                  vers (vec (repeatedly vcnt #(read-varint! bi)))]
              {:type :client-setup :versions vers})

            (= mt msg-server-setup)
            {:type :server-setup :version (read-varint! bi)}

            (= mt msg-announce)
            {:type :announce :ns-tuple (read-tuple! bi)}

            (= mt msg-announce-ok)
            {:type :announce-ok :ns-tuple (read-tuple! bi)}

            (= mt msg-subscribe)
            (let [sub-id (read-varint! bi)
                  alias  (read-varint! bi)
                  ns-t   (read-tuple! bi)
                  tname  (read-string! bi)]
              {:type :subscribe :sub-id sub-id :track-alias alias :ns-tuple ns-t :track-name tname})

            (= mt msg-subscribe-ok)
            {:type :subscribe-ok :sub-id (read-varint! bi)}

            (= mt msg-unsubscribe)
            {:type :unsubscribe :sub-id (read-varint! bi)}

            :else
            {:type :unknown :msg-type mt}))))))

;; ---------------------------------------------------------------------------
;; MoQ Subgroup-per-GOP Unidirectional Data Stream Codec
;; ---------------------------------------------------------------------------

(defn write-subgroup-header!
  "Write MoQ Subgroup Stream Header (type 0x04) at the start of a per-GOP QUIC uni-stream."
  [^OutputStream out {:keys [track-alias group-id subgroup-id priority]
                      :or   {subgroup-id 0 priority 128}}]
  (write-varint! out stream-subgroup-hdr)
  (write-varint! out (long track-alias))
  (write-varint! out (long group-id))
  (write-varint! out (long subgroup-id))
  (.write out (int priority))
  (.flush out))

(defn read-subgroup-header!
  [^InputStream in]
  (when-let [stype (read-varint! in)]
    (when (= (long stype) stream-subgroup-hdr)
      (let [alias (read-varint! in)
            gid   (read-varint! in)
            sgid  (read-varint! in)
            prio  (read-byte-eof in)]
        {:track-alias alias :group-id gid :subgroup-id sgid :priority prio}))))

(defn write-object!
  "Write one MoQ Object inside a Subgroup stream: [object-id][ts-ms][kind][flv-payload]."
  [^OutputStream out {:keys [object-id timestamp-ms kind ^bytes payload]}]
  (let [bos (ByteArrayOutputStream.)]
    (write-varint! bos (long (or timestamp-ms 0)))
    (.write bos (int kind))
    (when payload
      (.write bos payload 0 (alength payload)))
    (let [framed (.toByteArray bos)]
      (write-varint! out (long object-id))
      (write-varint! out (alength framed))
      (.write out framed 0 (alength framed))
      (.flush out))))

(defn read-object!
  "Read one MoQ Object from a Subgroup stream. Returns nil on FIN/EOF."
  [^InputStream in]
  (when-let [oid (read-varint! in)]
    (when-let [plen (read-varint! in)]
      (when-let [framed (read-exact! in (long plen))]
        (let [bi    (ByteArrayInputStream. framed)
              ts-ms (long (or (read-varint! bi) 0))
              kind  (.read bi)
              rem-n (.available bi)
              pay   (byte-array (max 0 rem-n))]
          (when (pos? rem-n)
            (.read bi pay 0 rem-n))
          {:object-id oid :timestamp-ms ts-ms :kind kind :payload pay})))))

(defn parse-moq-url
  "Parse moq://host:port/app/stream into {:host :port :app :name :stream-key :ns-tuple}."
  [^String url]
  (when-not (str/starts-with? url "moq://")
    (throw (ex-info "Invalid MoQ URL (must start with moq://)" {:url url})))
  (let [rest-s   (subs url 6)
        [hp path] (str/split rest-s #"/" 2)
        [host p]  (str/split hp #":" 2)
        [app nm]  (let [ps (str/split (or path "live/moq") #"/" 2)]
                    (if (= 2 (count ps)) ps ["live" (first ps)]))]
    {:host       (if (str/blank? host) "127.0.0.1" host)
     :port       (if p (Integer/parseInt p) 4443)
     :app        app
     :name       nm
     :stream-key (str "/" app "/" nm)
     :ns-tuple   [app nm]}))
