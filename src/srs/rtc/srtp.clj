(ns srs.rtc.srtp
  "Pure Clojure/JVM RFC 3711 SRTP (SRTP_AES128_CM_HMAC_SHA1_80) cipher.
   Supports AES-128-CM key derivation, RTP encryption + 80-bit HMAC-SHA1 authentication
   (protect-rtp), and authentication + decryption (unprotect-rtp)."
  (:import [java.util Arrays]
           [javax.crypto Cipher Mac]
           [javax.crypto.spec IvParameterSpec SecretKeySpec]))

(set! *warn-on-reflection* true)

(def ^:const auth-tag-len 10)

(defn- aes-ctr-keystream
  ^bytes [^bytes key ^bytes iv-16 ^long out-len]
  (let [c (Cipher/getInstance "AES/CTR/NoPadding")]
    (.init c Cipher/ENCRYPT_MODE (SecretKeySpec. key "AES") (IvParameterSpec. iv-16))
    (.doFinal c (byte-array out-len))))

(defn- derive-session-key
  "RFC 3711 Section 4.3.1 PRF key derivation for label (0=enc, 1=auth, 2=salt)."
  ^bytes [^bytes master-key ^bytes master-salt ^long label ^long out-len]
  (let [iv (byte-array 16)]
    ;; Copy 14-byte salt into iv[0..13], XOR label into iv[7]
    (System/arraycopy master-salt 0 iv 0 14)
    (aset-byte iv 7 (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 7))) label)))
    (aes-ctr-keystream master-key iv out-len)))

(defn create-context
  "Create an SRTP cipher context from 16-byte master key and 14-byte master salt."
  [^bytes master-key ^bytes master-salt]
  {:enc-key  (derive-session-key master-key master-salt 0 16)
   :auth-key (derive-session-key master-key master-salt 1 20)
   :salt     (derive-session-key master-key master-salt 2 14)
   :roc      (atom 0)
   :max-seq  (atom nil)})

(defn- rtp-header-len
  ^long [^bytes pkt ^long len]
  (when (>= len 12)
    (let [b0   (bit-and 0xFF (long (aget pkt 0)))
          cc   (bit-and b0 0x0F)
          ext? (not= 0 (bit-and b0 0x10))
          base (+ 12 (* 4 cc))]
      (if (and ext? (>= len (+ base 4)))
        (let [ext-words (bit-or (bit-shift-left (bit-and 0xFF (long (aget pkt (+ base 2)))) 8)
                                (bit-and 0xFF (long (aget pkt (+ base 3)))))]
          (+ base 4 (* 4 ext-words)))
        base))))

(defn- build-rtp-iv
  "Build 16-byte AES-CM IV = (salt << 16) XOR (SSRC << 64) XOR (index << 16)."
  ^bytes [^bytes salt ^long ssrc ^long idx]
  (let [iv (byte-array 16)]
    (System/arraycopy salt 0 iv 0 14)
    ;; XOR SSRC (bytes 4..7)
    (aset-byte iv 4 (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 4))) (bit-and 0xFF (unsigned-bit-shift-right ssrc 24)))))
    (aset-byte iv 5 (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 5))) (bit-and 0xFF (unsigned-bit-shift-right ssrc 16)))))
    (aset-byte iv 6 (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 6))) (bit-and 0xFF (unsigned-bit-shift-right ssrc 8)))))
    (aset-byte iv 7 (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 7))) (bit-and 0xFF ssrc))))
    ;; XOR 48-bit packet index (bytes 8..13)
    (aset-byte iv 8  (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 8)))  (bit-and 0xFF (unsigned-bit-shift-right idx 40)))))
    (aset-byte iv 9  (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 9)))  (bit-and 0xFF (unsigned-bit-shift-right idx 32)))))
    (aset-byte iv 10 (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 10))) (bit-and 0xFF (unsigned-bit-shift-right idx 24)))))
    (aset-byte iv 11 (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 11))) (bit-and 0xFF (unsigned-bit-shift-right idx 16)))))
    (aset-byte iv 12 (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 12))) (bit-and 0xFF (unsigned-bit-shift-right idx 8)))))
    (aset-byte iv 13 (unchecked-byte (bit-xor (bit-and 0xFF (long (aget iv 13))) (bit-and 0xFF idx))))
    iv))

(defn- read-u16 ^long [^bytes b ^long off]
  (bit-or (bit-shift-left (bit-and 0xFF (long (aget b off))) 8)
          (bit-and 0xFF (long (aget b (+ off 1))))))

(defn- read-u32 ^long [^bytes b ^long off]
  (bit-or (bit-shift-left (bit-and 0xFF (long (aget b off))) 24)
          (bit-shift-left (bit-and 0xFF (long (aget b (+ off 1)))) 16)
          (bit-shift-left (bit-and 0xFF (long (aget b (+ off 2)))) 8)
          (bit-and 0xFF (long (aget b (+ off 3))))))

(defn- compute-auth-tag
  ^bytes [^bytes auth-key ^bytes data ^long data-len ^long roc]
  (let [mac   (Mac/getInstance "HmacSHA1")
        roc-b (byte-array [(unchecked-byte (unsigned-bit-shift-right roc 24))
                           (unchecked-byte (unsigned-bit-shift-right roc 16))
                           (unchecked-byte (unsigned-bit-shift-right roc 8))
                           (unchecked-byte roc)])]
    (.init mac (SecretKeySpec. auth-key "HmacSHA1"))
    (.update mac data 0 (int data-len))
    (.update mac roc-b 0 4)
    (Arrays/copyOf (.doFinal mac) (int auth-tag-len))))

(defn- track-roc!
  [{:keys [roc max-seq]} ^long seq-num]
  (let [prev @max-seq
        cur-roc (long @roc)]
    (cond
      (nil? prev)
      (do (reset! max-seq seq-num) cur-roc)

      (and (< seq-num 0x4000) (> (long prev) 0xC000))
      (let [nr (inc cur-roc)]
        (reset! roc nr)
        (reset! max-seq seq-num)
        nr)

      :else
      (do
        (when (> seq-num (long prev))
          (reset! max-seq seq-num))
        cur-roc))))

(defn protect-rtp
  "Encrypt an RTP packet byte[] and append the 10-byte SRTP HMAC-SHA1-80 auth tag."
  ^bytes [{:keys [^bytes enc-key ^bytes auth-key ^bytes salt] :as ctx} ^bytes rtp]
  (let [n       (alength rtp)
        hdr-len (rtp-header-len rtp n)
        pay-len (- n hdr-len)
        seq-num (read-u16 rtp 2)
        ssrc    (read-u32 rtp 8)
        cur-roc (track-roc! ctx seq-num)
        idx     (bit-or (bit-shift-left (long cur-roc) 16) seq-num)
        iv      (build-rtp-iv salt ssrc idx)
        out     (byte-array (+ n auth-tag-len))]
    ;; Copy RTP header
    (System/arraycopy rtp 0 out 0 (int hdr-len))
    ;; Encrypt RTP payload with AES-128-CTR
    (when (pos? pay-len)
      (let [c (Cipher/getInstance "AES/CTR/NoPadding")]
        (.init c Cipher/ENCRYPT_MODE (SecretKeySpec. enc-key "AES") (IvParameterSpec. iv))
        (.doFinal c rtp (int hdr-len) (int pay-len) out (int hdr-len))))
    ;; Compute & append 10-byte HMAC-SHA1-80 auth tag
    (let [tag (compute-auth-tag auth-key out n cur-roc)]
      (System/arraycopy tag 0 out (int n) (int auth-tag-len)))
    out))

(defn unprotect-rtp
  "Verify 10-byte SRTP auth tag and decrypt RTP payload. Returns plain RTP byte[] or nil if invalid."
  ^bytes [{:keys [^bytes enc-key ^bytes auth-key ^bytes salt] :as ctx} ^bytes srtp ^long len]
  (when (> len (+ 12 auth-tag-len))
    (let [rtp-len (- len auth-tag-len)
          hdr-len (rtp-header-len srtp rtp-len)]
      (when (and hdr-len (<= hdr-len rtp-len))
        (let [seq-num  (read-u16 srtp 2)
              ssrc     (read-u32 srtp 8)
              cur-roc  (track-roc! ctx seq-num)
              ^bytes expected (compute-auth-tag auth-key srtp rtp-len cur-roc)
              ^bytes actual   (Arrays/copyOfRange srtp (int rtp-len) (int len))]
          (when (Arrays/equals expected actual)
            (let [idx     (bit-or (bit-shift-left (long cur-roc) 16) seq-num)
                  iv      (build-rtp-iv salt ssrc idx)
                  pay-len (- rtp-len hdr-len)
                  out     (byte-array rtp-len)]
              (System/arraycopy srtp 0 out 0 (int hdr-len))
              (when (pos? pay-len)
                (let [c (Cipher/getInstance "AES/CTR/NoPadding")]
                  (.init c Cipher/DECRYPT_MODE (SecretKeySpec. enc-key "AES") (IvParameterSpec. iv))
                  (.doFinal c srtp (int hdr-len) (int pay-len) out (int hdr-len))))
              out)))))))
