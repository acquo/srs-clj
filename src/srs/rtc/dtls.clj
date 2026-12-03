(ns srs.rtc.dtls
  "BouncyCastle DTLS 1.2 + use_srtp (RFC 5764) server for WebRTC.
   Auto-generates an ephemeral ECDSA P-256 self-signed certificate & SHA-256 SDP fingerprint
   at startup, performs DTLS-SRTP handshake over a per-session DatagramTransport, and exports
   inbound/outbound RFC 3711 SRTP contexts."
  (:require [clojure.string :as str]
            [srs.rtc.srtp :as srtp])
  (:import [java.math BigInteger]
           [java.security KeyPairGenerator MessageDigest SecureRandom]
           [java.security.spec ECGenParameterSpec]
           [java.util Arrays Date Hashtable]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]
           [org.bouncycastle.asn1.x500 X500Name]
           [org.bouncycastle.cert X509CertificateHolder]
           [org.bouncycastle.cert.jcajce JcaX509v3CertificateBuilder]
           [org.bouncycastle.operator.jcajce JcaContentSignerBuilder]
           [org.bouncycastle.tls Certificate CipherSuite DTLSServerProtocol DatagramTransport
            DefaultTlsServer ExporterLabel HashAlgorithm ProtocolVersion SRTPProtectionProfile
            SignatureAlgorithm SignatureAndHashAlgorithm TlsSRTPUtils TlsServerContext UseSRTPData]
           [org.bouncycastle.tls.crypto.impl.jcajce JcaDefaultTlsCredentialedSigner JcaTlsCertificate JcaTlsCryptoProvider]))

(set! *warn-on-reflection* true)

(defn dtls-packet?
  "Per RFC 5764 / RFC 7983 demux: first byte in 20..63 indicates DTLS."
  [^bytes buf ^long len]
  (and (>= len 13)
       (let [b0 (bit-and 0xFF (long (aget buf 0)))]
         (and (>= b0 20) (<= b0 63)))))

(defn generate-cert-bundle!
  "Generate an ephemeral ECDSA P-256 self-signed cert + SHA-256 fingerprint for WebRTC DTLS."
  []
  (let [rng      (SecureRandom.)
        kpg      (doto (KeyPairGenerator/getInstance "EC")
                   (.initialize (ECGenParameterSpec. "secp256r1") rng))
        kp       (.generateKeyPair kpg)
        now      (System/currentTimeMillis)
        not-bef  (Date. (- now 86400000))
        not-aft  (Date. (+ now (* 365 86400000)))
        subject  (X500Name. "CN=srs-clj-webrtc")
        builder  (JcaX509v3CertificateBuilder. subject (BigInteger/valueOf now) not-bef not-aft subject (.getPublic kp))
        signer   (.build (JcaContentSignerBuilder. "SHA256withECDSA") (.getPrivate kp))
        ^X509CertificateHolder holder (.build builder signer)
        der      (.getEncoded holder)
        digest   (.digest (MessageDigest/getInstance "SHA-256") der)
        fp       (str/join ":" (map #(format "%02X" (bit-and 0xFF (long %))) digest))]
    {:keypair     kp
     :cert-der    der
     :fingerprint fp}))

(defn- make-queue-transport
  [^LinkedBlockingQueue rx-q send-fn]
  (reify DatagramTransport
    (getReceiveLimit [_] 1500)
    (getSendLimit [_] 1200)
    (receive [_ buf off len wait-ms]
      (if-let [^bytes pkt (.poll rx-q (long wait-ms) TimeUnit/MILLISECONDS)]
        (let [n (min (alength pkt) (int len))]
          (System/arraycopy pkt 0 buf (int off) n)
          n)
        -1))
    (send [_ buf off len]
      (let [out (Arrays/copyOfRange buf (int off) (int (+ off len)))]
        (send-fn out)))
    (close [_] nil)))

(defn run-dtls-server-handshake!
  "Run DTLS 1.2 + use_srtp server handshake on `rx-q` + `send-fn`.
   Blocks until handshake completes (run in a Virtual Thread).
   Returns {:inbound-srtp :outbound-srtp} derived from EXTRACTOR-dtls_srtp."
  [cert-bundle ^LinkedBlockingQueue rx-q send-fn]
  (let [crypto    (.create (JcaTlsCryptoProvider.) (SecureRandom.))
        tls-cert  (Certificate. (into-array org.bouncycastle.tls.crypto.TlsCertificate
                                            [(JcaTlsCertificate. crypto ^bytes (:cert-der cert-bundle))]))
        priv-key  (.getPrivate ^java.security.KeyPair (:keypair cert-bundle))
        srtp-out  (atom nil)
        ctx-atom  (atom nil)
        server    (proxy [DefaultTlsServer] [crypto]
                    (init [^TlsServerContext c]
                      (proxy-super init c)
                      (reset! ctx-atom c))
                    (getSupportedVersions []
                      (into-array ProtocolVersion [ProtocolVersion/DTLSv12]))
                    (getSupportedCipherSuites []
                      (int-array [CipherSuite/TLS_ECDHE_ECDSA_WITH_AES_128_GCM_SHA256
                                  CipherSuite/TLS_ECDHE_ECDSA_WITH_AES_128_CBC_SHA]))
                    (getECDSASignerCredentials []
                      (let [^TlsServerContext ctx @ctx-atom]
                        (JcaDefaultTlsCredentialedSigner.
                         (org.bouncycastle.tls.crypto.TlsCryptoParameters. ctx)
                         crypto priv-key tls-cert
                         (SignatureAndHashAlgorithm. HashAlgorithm/sha256 SignatureAlgorithm/ecdsa))))
                    (processClientExtensions [^Hashtable client-exts]
                      (proxy-super processClientExtensions client-exts)
                      (when-let [u (TlsSRTPUtils/getUseSRTPExtension client-exts)]
                        (let [profs (.getProtectionProfiles u)]
                          (when (some #(= % SRTPProtectionProfile/SRTP_AES128_CM_HMAC_SHA1_80) profs)
                            (reset! srtp-out true)))))
                    (getServerExtensions []
                      (let [exts (or (proxy-super getServerExtensions) (Hashtable.))]
                        (TlsSRTPUtils/addUseSRTPExtension
                         exts
                         (UseSRTPData. (int-array [SRTPProtectionProfile/SRTP_AES128_CM_HMAC_SHA1_80])
                                       (byte-array 0)))
                        exts))
                    (notifyHandshakeComplete []
                      (let [^org.bouncycastle.tls.TlsServerContext ctx @ctx-atom
                            ;; 60 bytes: client_key(16) + server_key(16) + client_salt(14) + server_salt(14)
                            ekm  (.exportKeyingMaterial ctx ExporterLabel/dtls_srtp nil 60)
                            ckey (Arrays/copyOfRange ekm 0 16)
                            skey (Arrays/copyOfRange ekm 16 32)
                            csal (Arrays/copyOfRange ekm 32 46)
                            ssal (Arrays/copyOfRange ekm 46 60)]
                        (reset! srtp-out {:inbound-srtp  (srtp/create-context ckey csal)
                                          :outbound-srtp (srtp/create-context skey ssal)}))))
        proto     (DTLSServerProtocol.)
        transport (make-queue-transport rx-q send-fn)]
    (.accept proto server transport)
    @srtp-out))
