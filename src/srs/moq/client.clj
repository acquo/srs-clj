(ns srs.moq.client
  "Pure JVM IETF MoQ Transport (draft-ietf-moq-transport-07) Publish & Subscribe Client
   over real RFC 9000 QUIC (tech.kwik/kwik, ALPN 'moq-00').
   - Publish: Opens a fresh QUIC unidirectional Subgroup stream per GOP/Keyframe (0 HoL blocking!)
   - Subscribe: Connects over QUIC, sends CLIENT_SETUP + SUBSCRIBE, and delivers received GOP Objects."
  (:require [srs.core.gop-cache :as gop]
            [srs.moq.wire :as moq]
            [srs.rtmp.protocol :as proto])
  (:import [java.io OutputStream]
           [java.time Duration]
           [java.util.function Consumer]
           [tech.kwik.core QuicClientConnection QuicConnection QuicStream]
           [tech.kwik.core.log NullLogger]))

(set! *warn-on-reflection* true)

(defn- connect-quic!
  ^QuicClientConnection [^String host ^long port]
  (let [conn (-> (QuicClientConnection/newBuilder)
                 (.host host)
                 (.port (int port))
                 (.applicationProtocol moq/alpn-moq)
                 (.noServerCertificateCheck)
                 (.connectTimeout (Duration/ofSeconds 5))
                 (.maxOpenPeerInitiatedUnidirectionalStreams 200)
                 (.logger (NullLogger.))
                 (.build))]
    (.connect conn)
    conn))

(defn connect-publish!
  "Connect to a MoQ QUIC Relay (e.g. moq://127.0.0.1:4443/live/moq_stream),
   complete CLIENT_SETUP + ANNOUNCE, and return a publish client map compatible with send-tag!."
  [^String url]
  (let [{:keys [host port ns-tuple]} (moq/parse-moq-url url)
        ^QuicClientConnection conn (connect-quic! host port)
        ^QuicStream ctrl (.createStream conn true)
        ctrl-in   (.getInputStream ctrl)
        ctrl-out  (.getOutputStream ctrl)]
    (try
      (moq/write-client-setup! ctrl-out moq/role-publisher)
      (let [srv-setup (moq/read-ctrl-msg! ctrl-in)]
        (when-not (= :server-setup (:type srv-setup))
          (throw (ex-info "MoQ SERVER_SETUP failed" {:resp srv-setup}))))
      (moq/write-announce! ctrl-out ns-tuple)
      (let [ann-ok (moq/read-ctrl-msg! ctrl-in)]
        (when-not (= :announce-ok (:type ann-ok))
          (throw (ex-info "MoQ ANNOUNCE_OK failed" {:resp ann-ok}))))
      (let [group-id (atom 0)
            obj-id   (atom 0)
            cur-out  (atom nil)
            vid-seq  (atom nil)
            aud-seq  (atom nil)
            tx-lock  (Object.)]
        {:protocol :moq
         :url      url
         :conn     conn
         :ctrl     ctrl
         :group-id group-id
         :obj-id   obj-id
         :cur-out  cur-out
         :vid-seq  vid-seq
         :aud-seq  aud-seq
         :tx-lock  tx-lock
         :close!   (fn []
                     (locking tx-lock
                       (when-let [^OutputStream os @cur-out]
                         (try (.close os) (catch Exception _ nil))
                         (reset! cur-out nil)))
                     (try (.close conn) (catch Exception _ nil)))})
      (catch Exception e
        (try (.close conn) (catch Exception _ nil))
        (throw e)))))

(defn- open-new-group-stream!
  [{:keys [^QuicConnection conn group-id obj-id cur-out vid-seq aud-seq]}]
  (when-let [^OutputStream prev @cur-out]
    (try (.close prev) (catch Exception _ nil))
    (reset! cur-out nil))
  (let [gid (long (swap! group-id inc))
        ^QuicStream st (.createStream conn false)
        os  (.getOutputStream st)]
    (moq/write-subgroup-header! os {:track-alias 1 :group-id gid :subgroup-id 0 :priority 128})
    (reset! cur-out os)
    (reset! obj-id 0)
    (when-let [^bytes vs @vid-seq]
      (moq/write-object! os {:object-id    (long (swap! obj-id inc))
                             :timestamp-ms 0
                             :kind         moq/obj-kind-video-seq
                             :payload      vs}))
    (when-let [^bytes as @aud-seq]
      (moq/write-object! os {:object-id    (long (swap! obj-id inc))
                             :timestamp-ms 0
                             :kind         moq/obj-kind-audio-seq
                             :payload      as}))
    os))

(defn send-tag!
  "Send an FLV/RTMP media packet over MoQ QUIC. Every video keyframe opens a fresh
   QUIC unidirectional Subgroup stream (Group = GOP) so dropped/delayed GOPs never block newer ones."
  [{:keys [tx-lock cur-out obj-id vid-seq aud-seq] :as client}
   {:keys [message-type-id timestamp ^bytes payload] :as pkt}]
  (locking tx-lock
    (let [mtype (long message-type-id)
          ts-ms (long (or timestamp 0))]
      (cond
        (gop/video-seq-header? pkt)
        (do (reset! vid-seq payload) 0)

        (gop/audio-seq-header? pkt)
        (do (reset! aud-seq payload) 0)

        (= mtype proto/msg-video)
        (let [kf? (gop/video-keyframe? pkt)
              ^OutputStream os (if (or kf? (nil? @cur-out))
                                 (open-new-group-stream! client)
                                 @cur-out)]
          (moq/write-object! os {:object-id    (long (swap! obj-id inc))
                                 :timestamp-ms ts-ms
                                 :kind         (if kf? moq/obj-kind-video-kf moq/obj-kind-video-p)
                                 :payload      payload})
          (if payload (alength payload) 0))

        (= mtype proto/msg-audio)
        (if-let [^OutputStream os @cur-out]
          (do
            (moq/write-object! os {:object-id    (long (swap! obj-id inc))
                                   :timestamp-ms ts-ms
                                   :kind         moq/obj-kind-audio
                                   :payload      payload})
            (if payload (alength payload) 0))
          0)

        :else 0))))

(defn connect-subscribe!
  "Connect as a MoQ Subscriber over real QUIC and invoke `(on-object {:group-id :object-id :timestamp-ms :kind :payload})`
   for every media object received across per-GOP QUIC unidirectional streams."
  [^String url on-object]
  (let [{:keys [host port ns-tuple name]} (moq/parse-moq-url url)
        ^QuicClientConnection conn (connect-quic! host port)
        running? (atom true)]
    (.setPeerInitiatedStreamCallback
     conn
     (reify Consumer
       (accept [_ stream]
         (let [^QuicStream qs stream]
           (when (.isUnidirectional qs)
             (Thread/startVirtualThread
              (fn []
                (try
                  (let [in (.getInputStream qs)]
                    (when-let [{:keys [group-id]} (moq/read-subgroup-header! in)]
                      (loop []
                        (when @running?
                          (when-let [obj (moq/read-object! in)]
                            (on-object (assoc obj :group-id group-id))
                            (recur))))))
                  (catch Exception _ nil)))))))))
    (let [^QuicStream ctrl (.createStream conn true)
          ctrl-in          (.getInputStream ctrl)
          ctrl-out         (.getOutputStream ctrl)]
      (moq/write-client-setup! ctrl-out moq/role-subscriber)
      (let [srv-setup (moq/read-ctrl-msg! ctrl-in)]
        (when-not (= :server-setup (:type srv-setup))
          (.close conn)
          (throw (ex-info "MoQ SERVER_SETUP failed" {:resp srv-setup}))))
      (moq/write-subscribe! ctrl-out {:sub-id 1 :track-alias 1 :ns-tuple ns-tuple :track-name name})
      (let [sub-ok (moq/read-ctrl-msg! ctrl-in)]
        (when-not (= :subscribe-ok (:type sub-ok))
          (.close conn)
          (throw (ex-info "MoQ SUBSCRIBE_OK failed" {:resp sub-ok}))))
      {:conn   conn
       :close! (fn []
                 (reset! running? false)
                 (try (.close conn) (catch Exception _ nil)))})))
