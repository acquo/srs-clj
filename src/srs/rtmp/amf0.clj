(ns srs.rtmp.amf0
  "Pure Clojure AMF0 (Action Message Format 0) encoder and decoder."
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream DataInputStream DataOutputStream EOFException]
           [java.nio.charset StandardCharsets]
           [java.util Date]))

(set! *warn-on-reflection* true)

(def ^:const marker-number       0x00)
(def ^:const marker-boolean      0x01)
(def ^:const marker-string       0x02)
(def ^:const marker-object       0x03)
(def ^:const marker-null         0x05)
(def ^:const marker-undefined    0x06)
(def ^:const marker-ecma-array   0x08)
(def ^:const marker-object-end   0x09)
(def ^:const marker-strict-array 0x0A)
(def ^:const marker-date         0x0B)
(def ^:const marker-long-string  0x0C)

(defn- write-utf8-key!
  [^DataOutputStream out ^String s]
  (let [bs (.getBytes s StandardCharsets/UTF_8)]
    (.writeShort out (alength bs))
    (.write out bs)))

(defn- read-utf8-string
  [^DataInputStream in ^long len]
  (let [bs (byte-array len)]
    (.readFully in bs)
    (String. bs StandardCharsets/UTF_8)))

(declare encode-value! decode-value)

(defn encode-value!
  "Encode a single Clojure value in AMF0 format to a DataOutputStream."
  [^DataOutputStream out v]
  (cond
    (nil? v)
    (.writeByte out marker-null)

    (= v :amf0/undefined)
    (.writeByte out marker-undefined)

    (boolean? v)
    (do
      (.writeByte out marker-boolean)
      (.writeByte out (if v 1 0)))

    (number? v)
    (do
      (.writeByte out marker-number)
      (.writeDouble out (double v)))

    (string? v)
    (let [bs (.getBytes ^String v StandardCharsets/UTF_8)
          len (alength bs)]
      (if (<= len 0xFFFF)
        (do
          (.writeByte out marker-string)
          (.writeShort out len)
          (.write out bs))
        (do
          (.writeByte out marker-long-string)
          (.writeInt out len)
          (.write out bs))))

    (keyword? v)
    (encode-value! out (name v))

    (instance? Date v)
    (do
      (.writeByte out marker-date)
      (.writeDouble out (double (.getTime ^Date v)))
      (.writeShort out 0))

    (map? v)
    (let [ecma? (true? (:amf0/ecma-array (meta v)))]
      (if ecma?
        (do
          (.writeByte out marker-ecma-array)
          (.writeInt out (count v)))
        (.writeByte out marker-object))
      (doseq [[k val] v]
        (write-utf8-key! out (if (keyword? k) (name k) (str k)))
        (encode-value! out val))
      ;; Object end marker: 0x00 0x00 0x09
      (.writeShort out 0)
      (.writeByte out marker-object-end))

    (sequential? v)
    (do
      (.writeByte out marker-strict-array)
      (.writeInt out (count v))
      (doseq [item v]
        (encode-value! out item)))

    :else
    (throw (ex-info "Unsupported AMF0 value type" {:value v :type (type v)}))))

(defn encode-all
  "Encode a sequence of Clojure values into a single AMF0 byte array."
  ^bytes [values]
  (let [baos (ByteArrayOutputStream.)
        dos  (DataOutputStream. baos)]
    (doseq [v values]
      (encode-value! dos v))
    (.flush dos)
    (.toByteArray baos)))

(defn- decode-object-entries
  [^DataInputStream in]
  (loop [m (transient {})]
    (let [key-len (.readUnsignedShort in)]
      (if (zero? key-len)
        (let [end-marker (.readUnsignedByte in)]
          (if (= end-marker marker-object-end)
            (persistent! m)
            (throw (ex-info "Invalid AMF0 object end marker" {:marker end-marker}))))
        (let [k (read-utf8-string in key-len)
              v (decode-value in)]
          (recur (assoc! m k v)))))))

(defn decode-value
  "Decode a single AMF0 value from a DataInputStream."
  [^DataInputStream in]
  (let [marker (.readUnsignedByte in)]
    (case marker
      0x00 (.readDouble in)
      0x01 (not= 0 (.readUnsignedByte in))
      0x02 (let [len (.readUnsignedShort in)]
             (read-utf8-string in len))
      0x03 (decode-object-entries in)
      0x05 nil
      0x06 :amf0/undefined
      0x08 (do
             ;; 4-byte associative count (advisory per AMF0 spec)
             (.readInt in)
             (with-meta (decode-object-entries in) {:amf0/ecma-array true}))
      0x0A (let [cnt (.readInt in)]
             (vec (repeatedly cnt #(decode-value in))))
      0x0B (let [ms (.readDouble in)
                 _tz (.readShort in)]
             (Date. (long ms)))
      0x0C (let [len (Integer/toUnsignedLong (.readInt in))]
             (read-utf8-string in len))
      (throw (ex-info "Unsupported AMF0 marker" {:marker marker})))))

(defn decode-all
  "Decode all AMF0 values from a byte array into a vector."
  [^bytes data]
  (let [bais (ByteArrayInputStream. data)
        dis  (DataInputStream. bais)]
    (loop [acc (transient [])]
      (if (zero? (.available bais))
        (persistent! acc)
        (let [v (try
                  (decode-value dis)
                  (catch EOFException _ ::eof))]
          (if (= v ::eof)
            (persistent! acc)
            (recur (conj! acc v))))))))
