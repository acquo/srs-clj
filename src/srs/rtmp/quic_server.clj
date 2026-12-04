(ns srs.rtmp.quic-server
  "Pure JVM RTMP-over-QUIC Ingest/Edge Server (Tencent Cloud Live QUIC Agent style).
   Runs standard RTMP 1.0 (C0/C1/C2 handshake + AMF0 commands + FLV chunks) over a real
   RFC 9000 QUIC TLS 1.3 bidirectional stream (ALPN 'rtmp', via tech.kwik/kwik).
   Streams ingested over RTMP-over-QUIC are published directly into srs.core.hub and are
   immediately playable via HTTP-FLV, HLS, WebRTC WHEP, MoQ, SRT, and RTMP TCP!"
  (:require [srs.rtc.dtls :as dtls]
            [srs.rtmp.session :as session])
  (:import [java.io ByteArrayInputStream]
           [java.net DatagramSocket]
           [java.security KeyStore]
           [java.security.cert Certificate CertificateFactory]
           [tech.kwik.core QuicConnection QuicStream]
           [tech.kwik.core.log NullLogger]
           [tech.kwik.core.server ApplicationProtocolConnection ApplicationProtocolConnectionFactory
            ServerConnectionConfig ServerConnector]))

(set! *warn-on-reflection* true)

(def ^:const rtmp-quic-alpn "rtmp")

(defn- build-ephemeral-keystore!
  []
  (let [{:keys [keypair ^bytes cert-der]} (dtls/generate-cert-bundle!)
        cf   (CertificateFactory/getInstance "X.509")
        cert (.generateCertificate cf (ByteArrayInputStream. cert-der))
        ks   (doto (KeyStore/getInstance "PKCS12") (.load nil nil))]
    (.setKeyEntry ks "srs-clj-rtmpq"
                  (.getPrivate ^java.security.KeyPair keypair)
                  (.toCharArray "changeit")
                  (into-array Certificate [cert]))
    ks))

(defn- make-rtmp-quic-protocol-factory
  ^ApplicationProtocolConnectionFactory [hub config]
  (reify ApplicationProtocolConnectionFactory
    (createConnection [_ _protocol quic-conn]
      (let [^QuicConnection qc quic-conn]
        (reify ApplicationProtocolConnection
          (acceptPeerInitiatedStream [_ stream]
            (let [^QuicStream qs stream]
              (when (.isBidirectional qs)
                (Thread/startVirtualThread
                 (fn []
                   (session/handle-stream!
                    hub config "quic" 0
                    (.getInputStream qs)
                    (.getOutputStream qs)
                    (fn []
                      (try (.close (.getOutputStream qs)) (catch Exception _ nil))
                      (try (.close qc) (catch Exception _ nil))))))))))))))

(defn start-server!
  "Start the RTMP-over-QUIC UDP server (ALPN 'rtmp'). Pass port 0 for an ephemeral UDP port.
   Returns {:port int :alpn string :stop! fn}."
  [hub config port]
  (let [sock        (DatagramSocket. (int port))
        actual-port (.getLocalPort sock)
        ks          (build-ephemeral-keystore!)
        conn-cfg    (-> (ServerConnectionConfig/builder)
                        (.maxIdleTimeoutInSeconds 30)
                        (.maxConnectionBufferSize (* 4 1024 1024))
                        (.maxUnidirectionalStreamBufferSize (* 1024 1024))
                        (.maxBidirectionalStreamBufferSize (* 1024 1024))
                        (.maxOpenPeerInitiatedBidirectionalStreams 16)
                        (.maxOpenPeerInitiatedUnidirectionalStreams 16)
                        (.build))
        connector   (-> (ServerConnector/builder)
                        (.withSocket sock)
                        (.withConfiguration conn-cfg)
                        (.withKeyStore ks "srs-clj-rtmpq" (.toCharArray "changeit"))
                        (.withLogger (NullLogger.))
                        (.build))]
    (.registerApplicationProtocol connector rtmp-quic-alpn (make-rtmp-quic-protocol-factory hub config))
    (.start connector)
    {:port  actual-port
     :alpn  rtmp-quic-alpn
     :stop! (fn []
              (try (.close connector) (catch Exception _ nil))
              (try (.close sock) (catch Exception _ nil)))}))
