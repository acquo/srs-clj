(ns srs.flv.muxer
  "Pure Clojure FLV (Flash Video) container muxer for HTTP-FLV streaming."
  (:import [java.io OutputStream]))

(set! *warn-on-reflection* true)

(defn flv-header-bytes
  "Build the 13-byte FLV header (9-byte header + 4-byte PreviousTagSize0 = 0)."
  ^bytes
  ([] (flv-header-bytes true true))
  ([has-video? has-audio?]
   (let [flags (bit-or (if has-audio? 0x04 0x00)
                       (if has-video? 0x01 0x00))
         buf   (byte-array 13)]
     ;; Signature 'F' 'L' 'V'
     (aset-byte buf 0 (byte 0x46))
     (aset-byte buf 1 (byte 0x4C))
     (aset-byte buf 2 (byte 0x56))
     ;; Version 1
     (aset-byte buf 3 (byte 0x01))
     ;; TypeFlags
     (aset-byte buf 4 (unchecked-byte flags))
     ;; DataOffset = 9 (big-endian u32)
     (aset-byte buf 5 (byte 0x00))
     (aset-byte buf 6 (byte 0x00))
     (aset-byte buf 7 (byte 0x00))
     (aset-byte buf 8 (byte 0x09))
     ;; PreviousTagSize0 = 0 (bytes 9..12 already 0)
     buf)))

(defn encode-tag
  "Encode a single FLV tag (11-byte header + payload + 4-byte PreviousTagSize).
   tag-type: 8 = audio, 9 = video, 18 = script data."
  ^bytes [^long tag-type ^long timestamp ^bytes payload]
  (let [data-len  (if payload (alength payload) 0)
        tag-size  (+ 11 data-len)
        total-len (+ tag-size 4)
        ts        (max 0 timestamp)
        buf       (byte-array total-len)]
    ;; TagType (1 byte)
    (aset-byte buf 0 (unchecked-byte (bit-and tag-type 0xFF)))
    ;; DataSize (3 bytes big-endian)
    (aset-byte buf 1 (unchecked-byte (bit-and (unsigned-bit-shift-right data-len 16) 0xFF)))
    (aset-byte buf 2 (unchecked-byte (bit-and (unsigned-bit-shift-right data-len 8) 0xFF)))
    (aset-byte buf 3 (unchecked-byte (bit-and data-len 0xFF)))
    ;; Timestamp lower 24 bits (3 bytes big-endian)
    (aset-byte buf 4 (unchecked-byte (bit-and (unsigned-bit-shift-right ts 16) 0xFF)))
    (aset-byte buf 5 (unchecked-byte (bit-and (unsigned-bit-shift-right ts 8) 0xFF)))
    (aset-byte buf 6 (unchecked-byte (bit-and ts 0xFF)))
    ;; TimestampExtended upper 8 bits (1 byte)
    (aset-byte buf 7 (unchecked-byte (bit-and (unsigned-bit-shift-right ts 24) 0xFF)))
    ;; StreamID (3 bytes, always 0) -> bytes 8..10 already 0
    ;; Payload
    (when (pos? data-len)
      (System/arraycopy payload 0 buf 11 data-len))
    ;; PreviousTagSize = 11 + DataSize (4 bytes big-endian)
    (let [off (+ 11 data-len)]
      (aset-byte buf off       (unchecked-byte (bit-and (unsigned-bit-shift-right tag-size 24) 0xFF)))
      (aset-byte buf (+ off 1) (unchecked-byte (bit-and (unsigned-bit-shift-right tag-size 16) 0xFF)))
      (aset-byte buf (+ off 2) (unchecked-byte (bit-and (unsigned-bit-shift-right tag-size 8) 0xFF)))
      (aset-byte buf (+ off 3) (unchecked-byte (bit-and tag-size 0xFF))))
    buf))

(defn write-flv-header!
  ^long
  ([^OutputStream out] (write-flv-header! out true true))
  ([^OutputStream out has-video? has-audio?]
   (let [^bytes hdr (flv-header-bytes has-video? has-audio?)]
     (.write out hdr)
     (.flush out)
     (alength hdr))))

(defn write-flv-tag!
  ^long [^OutputStream out ^long tag-type ^long timestamp ^bytes payload]
  (let [^bytes tag (encode-tag tag-type timestamp payload)]
    (.write out tag)
    (.flush out)
    (alength tag)))
