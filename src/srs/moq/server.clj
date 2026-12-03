(ns srs.moq.server
  "Pure JVM IETF MoQ Transport (draft-ietf-moq-transport-07) Relay Server over real RFC 9000 QUIC
   (TLS 1.3 + ALPN 'moq-00' via tech.kwik/kwik).
   - MoQ Publish: ANNOUNCE + incoming per-GOP QUIC unidirectional Subgroup streams -> srs.core.hub
     (instantly playable on MoQ, WebRTC, SRT, RTMP, HTTP-FLV, and HLS!)
   - MoQ Subscribe: SUBSCRIBE -> subscribes to srs.core.hub and opens a fresh QUIC unidirectional
     stream for EVERY GOP/Keyframe (zero Head-of-Line blocking between GOPs!)."
  (:require [srs.core.gop-cache :as gop]
            [srs.core.hub :as hub]
            [srs.moq.wire :as moq]
            [srs.rtc.dtls :as dtls]
            [srs.rtmp.protocol :as proto])
  (:import [java.io ByteArrayInputStream OutputStream]
           [java.net DatagramSocket]
           [java.security KeyStore]
           [java.security.cert Certificate CertificateFactory]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]
           [tech.kwik.core QuicConnection QuicStream]
           [tech.kwik.core.log NullLogger]
           [tech.kwik.core.server ApplicationProtocolConnection ApplicationProtocolConnectionFactory
            ServerConnectionConfig ServerConnector]))

(set! *warn-on-reflection* true)

(defn- build-ephemeral-keystore!
  "Build an in-memory KeyStore holding a fresh BouncyCastle ECDSA P-256 self-signed X.509 cert."
  []
  (let [{:keys [keypair ^bytes cert-der]} (dtls/generate-cert-bundle!)
        cf   (CertificateFactory/getInstance "X.509")
        cert (.generateCertificate cf (ByteArrayInputStream. cert-der))
        ks   (doto (KeyStore/getInstance "PKCS12") (.load nil nil))]
    (.setKeyEntry ks "srs-clj"
                  (.getPrivate ^java.security.KeyPair keypair)
                  (.toCharArray "changeit")
                  (into-array Certificate [cert]))
    ks))

(defn- start-moq-subscriber-loop!
  "Virtual Thread subscribing to srs.core.hub and opening ONE fresh QUIC unidirectional stream
   per GOP/Keyframe (Subgroup-per-GOP) to eliminate inter-GOP Head-of-Line blocking."
  [hub ^QuicConnection conn {:keys [app name track-alias client-id running?]}]
  (let [sinfo {:app app :name name :stream-key (str "/" app "/" name)}
        {:keys [^LinkedBlockingQueue queue]} (hub/subscribe! hub sinfo client-id)]
    (hub/update-client! hub client-id {:type "moq-subscribe" :app app :stream name})
    (Thread/startVirtualThread
     (fn []
       (let [group-id    (volatile! 0)
             obj-id      (volatile! 0)
             cur-out     (volatile! nil)
             vid-seq     (volatile! nil)
             aud-seq     (volatile! nil)
             close-cur!  (fn []
                           (when-let [^OutputStream os @cur-out]
                             (try (.close os) (catch Exception _ nil))
                             (vreset! cur-out nil)))
             open-group! (fn []
                           (close-cur!)
                           (let [gid (long (vswap! group-id inc))
                                 ^QuicStream st (.createStream conn false)
                                 os (.getOutputStream st)]
                             (moq/write-subgroup-header! os {:track-alias track-alias
                                                             :group-id    gid
                                                             :subgroup-id 0
                                                             :priority    128})
                             (vreset! cur-out os)
                             (vreset! obj-id 0)
                             ;; Include cached sequence headers at the start of every new GOP stream!
                             (when-let [^bytes vs @vid-seq]
                               (moq/write-object! os {:object-id    (long (vswap! obj-id inc))
                                                      :timestamp-ms 0
                                                      :kind         moq/obj-kind-video-seq
                                                      :payload      vs}))
                             (when-let [^bytes as @aud-seq]
                               (moq/write-object! os {:object-id    (long (vswap! obj-id inc))
                                                      :timestamp-ms 0
                                                      :kind         moq/obj-kind-audio-seq
                                                      :payload      as}))
                             os))]
         (try
           (while @running?
             (let [pkt (.poll queue 200 TimeUnit/MILLISECONDS)]
               (cond
                 (nil? pkt) nil
                 (= :unpublish (:event pkt)) (reset! running? false)
                 :else
                 (let [mtype (long (:message-type-id pkt))
                       ts-ms (long (or (:timestamp pkt) 0))
                       ^bytes pay (:payload pkt)]
                   (cond
                     (gop/video-seq-header? pkt)
                     (vreset! vid-seq pay)

                     (gop/audio-seq-header? pkt)
                     (vreset! aud-seq pay)

                     (= mtype proto/msg-video)
                     (let [kf? (gop/video-keyframe? pkt)
                           ^OutputStream os (if (or kf? (nil? @cur-out))
                                              (open-group!)
                                              @cur-out)]
                       (moq/write-object! os {:object-id    (long (vswap! obj-id inc))
                                              :timestamp-ms ts-ms
                                              :kind         (if kf? moq/obj-kind-video-kf moq/obj-kind-video-p)
                                              :payload      pay}))

                     (= mtype proto/msg-audio)
                     (when-let [^OutputStream os @cur-out]
                       (moq/write-object! os {:object-id    (long (vswap! obj-id inc))
                                              :timestamp-ms ts-ms
                                              :kind         moq/obj-kind-audio
                                              :payload      pay})))))))
           (catch Exception _ nil)
           (finally
             (close-cur!)
             (reset! running? false)
             (hub/unsubscribe! hub (:stream-key sinfo) client-id)
             (hub/unregister-client! hub client-id))))))))

(defn- handle-uni-publish-stream!
  "Read one per-GOP QUIC unidirectional Subgroup stream from a MoQ Publisher and broadcast to Hub."
  [hub pub-info-atom ^QuicStream stream]
  (Thread/startVirtualThread
   (fn []
     (try
       (let [in (.getInputStream stream)]
         (when-let [_hdr (moq/read-subgroup-header! in)]
           (loop []
             (when-let [{:keys [timestamp-ms kind ^bytes payload]} (moq/read-object! in)]
               (when-let [{:keys [stream-key]} @pub-info-atom]
                 (let [mtype (cond
                               (or (= kind moq/obj-kind-video-seq)
                                   (= kind moq/obj-kind-video-kf)
                                   (= kind moq/obj-kind-video-p))   proto/msg-video
                               (or (= kind moq/obj-kind-audio-seq)
                                   (= kind moq/obj-kind-audio))     proto/msg-audio
                               :else nil)]
                   (when mtype
                     (hub/broadcast! hub stream-key {:message-type-id mtype
                                                     :timestamp       timestamp-ms
                                                     :payload         payload}))))
               (recur)))))
       (catch Exception _ nil)))))

(defn- handle-control-stream!
  "Handle the MoQ Bidirectional Control Stream (CLIENT_SETUP, ANNOUNCE, SUBSCRIBE, UNSUBSCRIBE)."
  [hub ^QuicConnection conn pub-info-atom subs-atom ^QuicStream stream]
  (Thread/startVirtualThread
   (fn []
     (let [in  (.getInputStream stream)
           out (.getOutputStream stream)]
       (try
         (loop []
           (when-let [msg (moq/read-ctrl-msg! in)]
             (case (:type msg)
               :client-setup
               (moq/write-server-setup! out moq/role-pubsub)

               :announce
               (let [ns-t   (:ns-tuple msg)
                     app    (or (first ns-t) "live")
                     nm     (or (second ns-t) "moq")
                     sinfo  {:app app :name nm :stream-key (str "/" app "/" nm)}
                     cid    (hub/register-client! hub {:ip "quic" :port 0})]
                 (hub/publish-start! hub sinfo cid)
                 (hub/update-client! hub cid {:type "moq-publish" :app app :stream nm})
                 (reset! pub-info-atom (assoc sinfo :client-id cid))
                 (moq/write-announce-ok! out ns-t)
                 (println (format "[MoQ] Publisher announced over QUIC: %s" (:stream-key sinfo))))

               :subscribe
               (let [ns-t   (:ns-tuple msg)
                     app    (or (first ns-t) "live")
                     nm     (or (second ns-t) (:track-name msg) "moq")
                     cid    (hub/register-client! hub {:ip "quic" :port 0})
                     run?   (atom true)
                     sub-id (:sub-id msg)]
                 (swap! subs-atom assoc sub-id run?)
                 (moq/write-subscribe-ok! out sub-id)
                 (println (format "[MoQ] Subscriber joined over QUIC: /%s/%s (sub=%d)" app nm sub-id))
                 (start-moq-subscriber-loop! hub conn {:app         app
                                                       :name        nm
                                                       :track-alias (:track-alias msg)
                                                       :client-id   cid
                                                       :running?    run?}))

               :unsubscribe
               (when-let [run? (get @subs-atom (:sub-id msg))]
                 (reset! run? false)
                 (swap! subs-atom dissoc (:sub-id msg)))

               nil)
             (recur)))
         (catch Exception _ nil)
         (finally
           (doseq [[_ r] @subs-atom] (reset! r false))
           (when-let [{:keys [stream-key client-id]} @pub-info-atom]
             (hub/publish-stop! hub stream-key client-id)
             (hub/unregister-client! hub client-id))))))))

(defn start-moq-server!
  "Start the pure JVM QUIC MoQ Transport Relay Server on `:moq-port` (default 4443, 0 = ephemeral, nil/neg = disabled)."
  [hub cfg]
  (let [raw-port (if (contains? cfg :moq-port) (:moq-port cfg) 4443)]
    (when (and (some? raw-port) (>= (long raw-port) 0))
      (let [sock       (DatagramSocket. (int (long raw-port)))
            local-port (.getLocalPort sock)
            ks         (build-ephemeral-keystore!)
            s-cfg      (-> (ServerConnectionConfig/builder)
                           (.maxIdleTimeoutInSeconds 30)
                           (.maxConnectionBufferSize (* 4 1024 1024))
                           (.maxUnidirectionalStreamBufferSize (* 1024 1024))
                           (.maxBidirectionalStreamBufferSize (* 256 1024))
                           (.maxOpenPeerInitiatedUnidirectionalStreams 200)
                           (.maxOpenPeerInitiatedBidirectionalStreams 16)
                           (.build))
            connector  (-> (ServerConnector/builder)
                           (.withSocket sock)
                           (.withKeyStore ks "srs-clj" (.toCharArray "changeit"))
                           (.withConfiguration s-cfg)
                           (.withLogger (NullLogger.))
                           (.build))
            factory    (reify ApplicationProtocolConnectionFactory
                         (createConnection [_ _proto conn]
                           (let [pub-info (atom nil)
                                 subs     (atom {})]
                             (reify ApplicationProtocolConnection
                               (acceptPeerInitiatedStream [_ stream]
                                 (if (.isBidirectional ^QuicStream stream)
                                   (handle-control-stream! hub conn pub-info subs stream)
                                   (handle-uni-publish-stream! hub pub-info stream)))))))]
        (.registerApplicationProtocol connector moq/alpn-moq factory)
        (.start connector)
        {:port  local-port
         :stop! (fn []
                  (try (.close connector) (catch Exception _ nil))
                  (try (.close sock) (catch Exception _ nil)))}))))
