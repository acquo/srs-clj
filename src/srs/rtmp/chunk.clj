(ns srs.rtmp.chunk
  "RTMP Chunk Stream layer: chunk splitting, reassembly, and header compression."
  (:import [java.io ByteArrayOutputStream DataInputStream DataOutputStream EOFException InputStream OutputStream]))

(set! *warn-on-reflection* true)

(def ^:const default-chunk-size 128)
(def ^:const extended-timestamp-threshold 0xFFFFFF)

(defn create-reader-state
  "Create mutable state for reading RTMP chunks from a connection."
  []
  {:chunk-size (atom default-chunk-size)
   :streams    (atom {})
   :bytes-read (atom 0)})

(defn create-writer-state
  "Create mutable state for writing RTMP chunks to a connection."
  []
  {:chunk-size    (atom default-chunk-size)
   :bytes-written (atom 0)})

(defn set-chunk-size!
  [state ^long new-size]
  (when (pos? new-size)
    (reset! (:chunk-size state) (bit-and new-size 0x7FFFFFFF))))

(defn- read-u24-be
  ^long [^DataInputStream in]
  (let [b1 (.readUnsignedByte in)
        b2 (.readUnsignedByte in)
        b3 (.readUnsignedByte in)]
    (bit-or (bit-shift-left b1 16)
            (bit-shift-left b2 8)
            b3)))

(defn- read-u32-be
  ^long [^DataInputStream in]
  (Integer/toUnsignedLong (.readInt in)))

(defn- read-u32-le
  ^long [^DataInputStream in]
  (let [b1 (.readUnsignedByte in)
        b2 (.readUnsignedByte in)
        b3 (.readUnsignedByte in)
        b4 (.readUnsignedByte in)]
    (bit-or b1
            (bit-shift-left b2 8)
            (bit-shift-left b3 16)
            (bit-shift-left b4 24))))

(defn- write-u24-be!
  [^DataOutputStream out ^long v]
  (.writeByte out (bit-and (unsigned-bit-shift-right v 16) 0xFF))
  (.writeByte out (bit-and (unsigned-bit-shift-right v 8) 0xFF))
  (.writeByte out (bit-and v 0xFF)))

(defn- write-u32-le!
  [^DataOutputStream out ^long v]
  (.writeByte out (bit-and v 0xFF))
  (.writeByte out (bit-and (unsigned-bit-shift-right v 8) 0xFF))
  (.writeByte out (bit-and (unsigned-bit-shift-right v 16) 0xFF))
  (.writeByte out (bit-and (unsigned-bit-shift-right v 24) 0xFF)))

(defn- write-basic-header!
  ^long [^DataOutputStream out ^long fmt ^long csid]
  (cond
    (< csid 64)
    (do
      (.writeByte out (bit-or (bit-shift-left fmt 6) csid))
      1)

    (< csid 320)
    (do
      (.writeByte out (bit-shift-left fmt 6))
      (.writeByte out (- csid 64))
      2)

    :else
    (let [v (- csid 64)]
      (.writeByte out (bit-or (bit-shift-left fmt 6) 1))
      (.writeByte out (bit-and v 0xFF))
      (.writeByte out (bit-and (unsigned-bit-shift-right v 8) 0xFF))
      3)))

(defn read-message
  "Read chunks from DataInputStream until a complete RTMP message is assembled.
   Returns a map:
   {:csid :timestamp :message-length :message-type-id :message-stream-id :payload}
   or nil on clean EOF."
  [^DataInputStream in reader-state]
  (loop []
    (let [b0 (.read in)]
      (if (neg? b0)
        nil
        (let [fmt       (bit-and (unsigned-bit-shift-right b0 6) 0x03)
              csid-low  (bit-and b0 0x3F)
              [csid hdr-bytes-0]
              (case csid-low
                0 [(+ 64 (.readUnsignedByte in)) 2]
                1 (let [b1 (.readUnsignedByte in)
                        b2 (.readUnsignedByte in)]
                    [(+ 64 b1 (* 256 b2)) 3])
                [csid-low 1])
              prev      (get @(:streams reader-state) csid
                             {:timestamp 0
                              :timestamp-delta 0
                              :message-length 0
                              :message-type-id 0
                              :message-stream-id 0
                              :extended-timestamp? false
                              :payload-baos nil})
              prev-baos ^ByteArrayOutputStream (:payload-baos prev)
              continuing? (and (some? prev-baos) (pos? (.size prev-baos)))

              [cur hdr-bytes-1]
              (case fmt
                0 (let [ts     (read-u24-be in)
                        mlen   (read-u24-be in)
                        mtype  (.readUnsignedByte in)
                        msid   (read-u32-le in)
                        ext?   (= ts extended-timestamp-threshold)
                        real-ts (if ext? (read-u32-be in) ts)]
                    [(assoc prev
                            :timestamp real-ts
                            :timestamp-delta 0
                            :message-length mlen
                            :message-type-id mtype
                            :message-stream-id msid
                            :extended-timestamp? ext?
                            :payload-baos (ByteArrayOutputStream. (int (max 0 mlen))))
                     (+ 11 (if ext? 4 0))])

                1 (let [delta  (read-u24-be in)
                        mlen   (read-u24-be in)
                        mtype  (.readUnsignedByte in)
                        ext?   (= delta extended-timestamp-threshold)
                        real-d (if ext? (read-u32-be in) delta)]
                    [(assoc prev
                            :timestamp (+ ^long (:timestamp prev) real-d)
                            :timestamp-delta real-d
                            :message-length mlen
                            :message-type-id mtype
                            :extended-timestamp? ext?
                            :payload-baos (ByteArrayOutputStream. (int (max 0 mlen))))
                     (+ 7 (if ext? 4 0))])

                2 (let [delta  (read-u24-be in)
                        ext?   (= delta extended-timestamp-threshold)
                        real-d (if ext? (read-u32-be in) delta)]
                    [(assoc prev
                            :timestamp (+ ^long (:timestamp prev) real-d)
                            :timestamp-delta real-d
                            :extended-timestamp? ext?
                            :payload-baos (ByteArrayOutputStream. (int (max 0 ^long (:message-length prev)))))
                     (+ 3 (if ext? 4 0))])

                3 (let [ext?   (boolean (:extended-timestamp? prev))
                        ext-ts (when ext? (read-u32-be in))
                        new-ts (cond
                                 continuing? (:timestamp prev)
                                 ext?        (if (zero? ^long (:timestamp-delta prev))
                                               ext-ts
                                               (+ ^long (:timestamp prev) ^long ext-ts))
                                 :else       (+ ^long (:timestamp prev) ^long (:timestamp-delta prev)))
                        baos   (if continuing?
                                 prev-baos
                                 (ByteArrayOutputStream. (int (max 0 ^long (:message-length prev)))))]
                    [(assoc prev
                            :timestamp new-ts
                            :payload-baos baos)
                     (if ext? 4 0)]))

              baos      ^ByteArrayOutputStream (:payload-baos cur)
              mlen      ^long (:message-length cur)
              remaining (- mlen (.size baos))
              csize     ^long @(:chunk-size reader-state)
              to-read   (int (min remaining csize))
              buf       (byte-array to-read)]
          (when (pos? to-read)
            (.readFully in buf))
          (.write baos buf 0 to-read)
          (swap! (:bytes-read reader-state) + hdr-bytes-0 hdr-bytes-1 to-read)
          (if (>= (.size baos) mlen)
            (let [payload (.toByteArray baos)]
              (swap! (:streams reader-state) assoc csid (assoc cur :payload-baos nil))
              {:csid              csid
               :timestamp         (:timestamp cur)
               :message-length    mlen
               :message-type-id   (:message-type-id cur)
               :message-stream-id (:message-stream-id cur)
               :payload           payload})
            (do
              (swap! (:streams reader-state) assoc csid cur)
              (recur))))))))

(defn write-message!
  "Write an RTMP message split into chunks to DataOutputStream.
   Message map keys: :csid, :timestamp, :message-type-id, :message-stream-id, :payload (byte[]).
   Flushes the stream when done and returns total bytes written."
  ^long [^DataOutputStream out writer-state {:keys [csid timestamp message-type-id message-stream-id payload]}]
  (let [^bytes data (or payload (byte-array 0))
        total-len   (alength data)
        csize       ^long @(:chunk-size writer-state)
        ts          (long (or timestamp 0))
        ext?        (>= ts extended-timestamp-threshold)
        hdr-ts      (if ext? extended-timestamp-threshold ts)
        csid-l      (long (or csid 3))
        mtype-l     (long message-type-id)
        msid-l      (long (or message-stream-id 0))]
    (loop [offset  0
           first?  true
           written 0]
      (let [chunk-len (int (min csize (- total-len offset)))
            hdr-bytes
            (if first?
              (let [b0 (write-basic-header! out 0 csid-l)]
                (write-u24-be! out hdr-ts)
                (write-u24-be! out total-len)
                (.writeByte out (int mtype-l))
                (write-u32-le! out msid-l)
                (when ext?
                  (.writeInt out (unchecked-int ts)))
                (+ b0 11 (if ext? 4 0)))
              (let [b0 (write-basic-header! out 3 csid-l)]
                (when ext?
                  (.writeInt out (unchecked-int ts)))
                (+ b0 (if ext? 4 0))))]
        (when (pos? chunk-len)
          (.write out data offset chunk-len))
        (let [next-offset (+ offset chunk-len)
              new-written (+ written hdr-bytes chunk-len)]
          (if (< next-offset total-len)
            (recur next-offset false new-written)
            (do
              (.flush out)
              (swap! (:bytes-written writer-state) + new-written)
              new-written)))))))
