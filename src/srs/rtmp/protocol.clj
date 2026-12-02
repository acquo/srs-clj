(ns srs.rtmp.protocol
  "RTMP Protocol Control, User Control, Command, and Data message constructors and parsers."
  (:require [srs.rtmp.amf0 :as amf0])
  (:import [java.io ByteArrayOutputStream DataOutputStream]))

(set! *warn-on-reflection* true)

;; Message Type IDs
(def ^:const msg-set-chunk-size      1)
(def ^:const msg-abort               2)
(def ^:const msg-ack                 3)
(def ^:const msg-user-control        4)
(def ^:const msg-window-ack-size     5)
(def ^:const msg-set-peer-bandwidth  6)
(def ^:const msg-audio               8)
(def ^:const msg-video               9)
(def ^:const msg-data-amf3          15)
(def ^:const msg-command-amf3       17)
(def ^:const msg-data-amf0          18)
(def ^:const msg-command-amf0       20)
(def ^:const msg-aggregate          22)

;; User Control Event Types
(def ^:const uc-stream-begin         0)
(def ^:const uc-stream-eof           1)
(def ^:const uc-stream-dry           2)
(def ^:const uc-set-buffer-length    3)
(def ^:const uc-stream-is-recorded   4)
(def ^:const uc-ping-request         6)
(def ^:const uc-ping-response        7)

;; Default Chunk Stream IDs
(def ^:const csid-protocol-control   2)
(def ^:const csid-command            3)
(def ^:const csid-audio              4)
(def ^:const csid-data               5)
(def ^:const csid-video              6)

(defn read-u32-be
  "Read a big-endian unsigned 32-bit integer from a byte array at offset."
  ^long [^bytes buf ^long offset]
  (bit-or (bit-shift-left (bit-and (long (aget buf offset)) 0xFF) 24)
          (bit-shift-left (bit-and (long (aget buf (+ offset 1))) 0xFF) 16)
          (bit-shift-left (bit-and (long (aget buf (+ offset 2))) 0xFF) 8)
          (bit-and (long (aget buf (+ offset 3))) 0xFF)))

(defn- u32-be-bytes
  ^bytes [^long v]
  (let [baos (ByteArrayOutputStream. 4)
        dos  (DataOutputStream. baos)]
    (.writeInt dos (unchecked-int v))
    (.toByteArray baos)))

(defn set-chunk-size-msg
  [^long chunk-size]
  {:csid              csid-protocol-control
   :timestamp         0
   :message-type-id   msg-set-chunk-size
   :message-stream-id 0
   :payload           (u32-be-bytes (bit-and chunk-size 0x7FFFFFFF))})

(defn window-ack-size-msg
  [^long window-size]
  {:csid              csid-protocol-control
   :timestamp         0
   :message-type-id   msg-window-ack-size
   :message-stream-id 0
   :payload           (u32-be-bytes window-size)})

(defn set-peer-bandwidth-msg
  ([^long bandwidth] (set-peer-bandwidth-msg bandwidth 2))
  ([^long bandwidth ^long limit-type]
   (let [baos (ByteArrayOutputStream. 5)
         dos  (DataOutputStream. baos)]
     (.writeInt dos (unchecked-int bandwidth))
     (.writeByte dos (int limit-type))
     {:csid              csid-protocol-control
      :timestamp         0
      :message-type-id   msg-set-peer-bandwidth
      :message-stream-id 0
      :payload           (.toByteArray baos)})))

(defn ack-msg
  [^long sequence-number]
  {:csid              csid-protocol-control
   :timestamp         0
   :message-type-id   msg-ack
   :message-stream-id 0
   :payload           (u32-be-bytes sequence-number)})

(defn user-control-msg
  [^long event-type ^long stream-id]
  (let [baos (ByteArrayOutputStream. 6)
        dos  (DataOutputStream. baos)]
    (.writeShort dos (int event-type))
    (.writeInt dos (unchecked-int stream-id))
    {:csid              csid-protocol-control
     :timestamp         0
     :message-type-id   msg-user-control
     :message-stream-id 0
     :payload           (.toByteArray baos)}))

(defn command-msg
  ([values] (command-msg 0 values))
  ([stream-id values]
   {:csid              csid-command
    :timestamp         0
    :message-type-id   msg-command-amf0
    :message-stream-id stream-id
    :payload           (amf0/encode-all values)}))

(defn data-msg
  ([stream-id values] (data-msg stream-id 0 values))
  ([stream-id timestamp values]
   {:csid              csid-data
    :timestamp         timestamp
    :message-type-id   msg-data-amf0
    :message-stream-id stream-id
    :payload           (amf0/encode-all values)}))

(def supported-fourcc-list
  "Enhanced RTMP FourCC codecs supported by srs-clj."
  ["hvc1" "av01" "vp09"])

(defn connect-result-msg
  ([tx-id object-encoding] (connect-result-msg tx-id object-encoding nil))
  ([tx-id object-encoding client-fourcc-list]
   (let [info (cond-> {"level"          "status"
                       "code"           "NetConnection.Connect.Success"
                       "description"    "Connection succeeded."
                       "objectEncoding" (double (or object-encoding 0))}
                (seq client-fourcc-list)
                (assoc "fourCcList" supported-fourcc-list))]
     (command-msg
      0
      ["_result"
       (double (or tx-id 1))
       {"fmsVer"       "FMS/3,5,3,888"
        "capabilities" 127.0
        "mode"         1.0}
       info]))))

(defn result-msg
  ([tx-id] (result-msg tx-id nil nil))
  ([tx-id props info]
   (command-msg 0 ["_result" (double (or tx-id 0)) props info])))

(defn create-stream-result-msg
  [tx-id stream-id]
  (command-msg 0 ["_result" (double (or tx-id 0)) nil (double stream-id)]))

(defn on-status-msg
  [stream-id level code description]
  (command-msg
   stream-id
   ["onStatus"
    0.0
    nil
    {"level"       level
     "code"        code
     "description" description}]))

(defn decode-command
  "Decode an AMF0 (or AMF3-prefixed AMF0) command message payload."
  [{:keys [message-type-id ^bytes payload]}]
  (if (= message-type-id msg-command-amf3)
    ;; AMF3 command messages have a leading 0x00 byte before AMF0 payload
    (let [n (alength payload)]
      (if (pos? n)
        (let [trimmed (byte-array (dec n))]
          (System/arraycopy payload 1 trimmed 0 (dec n))
          (amf0/decode-all trimmed))
        []))
    (amf0/decode-all payload)))

(defn decode-data
  "Decode an AMF0 data message payload (e.g., @setDataFrame / onMetaData)."
  [{:keys [message-type-id ^bytes payload]}]
  (if (= message-type-id msg-data-amf3)
    (let [n (alength payload)]
      (if (pos? n)
        (let [trimmed (byte-array (dec n))]
          (System/arraycopy payload 1 trimmed 0 (dec n))
          (amf0/decode-all trimmed))
        []))
    (amf0/decode-all payload)))
