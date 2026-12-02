(ns srs.rtmp.handshake
  "RTMP 1.0 Simple Handshake (C0/C1/C2 <-> S0/S1/S2)."
  (:import [java.io DataInputStream DataOutputStream]
           [java.security SecureRandom]))

(set! *warn-on-reflection* true)

(def ^:const rtmp-version 3)
(def ^:const handshake-size 1536)

(def ^:private ^SecureRandom rng (SecureRandom.))

(defn- write-u32-be-into!
  [^bytes buf ^long offset ^long v]
  (aset-byte buf offset       (unchecked-byte (bit-and (unsigned-bit-shift-right v 24) 0xFF)))
  (aset-byte buf (+ offset 1) (unchecked-byte (bit-and (unsigned-bit-shift-right v 16) 0xFF)))
  (aset-byte buf (+ offset 2) (unchecked-byte (bit-and (unsigned-bit-shift-right v 8) 0xFF)))
  (aset-byte buf (+ offset 3) (unchecked-byte (bit-and v 0xFF))))

(defn- make-random-packet
  ^bytes [^long timestamp]
  (let [buf (byte-array handshake-size)]
    (.nextBytes rng buf)
    (write-u32-be-into! buf 0 timestamp)
    ;; Bytes 4..7 are zero for simple handshake
    (write-u32-be-into! buf 4 0)
    buf))

(defn server-handshake!
  "Perform server-side RTMP simple handshake over DataInputStream / DataOutputStream.
   Throws ex-info if client sends an unsupported RTMP version."
  [^DataInputStream in ^DataOutputStream out]
  (let [c0 (.readUnsignedByte in)]
    (when (not= c0 rtmp-version)
      (throw (ex-info "Unsupported RTMP version" {:version c0})))
    (let [c1 (byte-array handshake-size)]
      (.readFully in c1)
      (let [now (long (quot (System/currentTimeMillis) 1000))
            ^bytes s1 (make-random-packet now)
            s2  (byte-array handshake-size)]
        ;; S2 echoes C1's time (0..3), puts server time in (4..7), echoes C1 random (8..1535)
        (System/arraycopy c1 0 s2 0 handshake-size)
        (write-u32-be-into! s2 4 now)
        (.writeByte out rtmp-version)
        (.write out s1)
        (.write out s2)
        (.flush out))
      ;; Read and discard C2
      (let [c2 (byte-array handshake-size)]
        (.readFully in c2))
      true)))

(defn client-handshake!
  "Perform client-side RTMP simple handshake (useful for tests and RTMP relay/forward)."
  [^DataInputStream in ^DataOutputStream out]
  (let [now (long (quot (System/currentTimeMillis) 1000))
        ^bytes c1 (make-random-packet now)]
    (.writeByte out rtmp-version)
    (.write out c1)
    (.flush out)
    (let [s0 (.readUnsignedByte in)]
      (when (not= s0 rtmp-version)
        (throw (ex-info "Unsupported server RTMP version" {:version s0})))
      (let [s1 (byte-array handshake-size)
            s2 (byte-array handshake-size)]
        (.readFully in s1)
        (.readFully in s2)
        ;; Send C2 echoing S1
        (.write out s1)
        (.flush out)
        true))))
