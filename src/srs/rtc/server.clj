(ns srs.rtc.server
  "Pure Clojure/JVM WebRTC (WHEP Play + WHIP Publish) UDP Engine.
   Single DatagramSocket demuxing STUN (ICE-Lite), DTLS 1.2 + use_srtp (BouncyCastle),
   and RFC 3711 SRTP / RFC 6184 H.264 RTP — directly connected to srs.core.hub!"
  (:require [clojure.string :as str]
            [srs.core.gop-cache :as gop]
            [srs.core.hub :as hub]
            [srs.hls.ts-muxer :as ts-mux]
            [srs.rtc.dtls :as dtls]
            [srs.rtc.rtp-h264 :as rtp-h264]
            [srs.rtc.sdp :as sdp]
            [srs.rtc.srtp :as srtp]
            [srs.rtc.stun :as stun]
            [srs.rtmp.protocol :as proto])
  (:import [java.net DatagramPacket DatagramSocket InetAddress SocketException]
           [java.security SecureRandom]
           [java.util Arrays]
           [java.util.concurrent ConcurrentHashMap LinkedBlockingQueue TimeUnit]))

(set! *warn-on-reflection* true)

(def ^:private ^SecureRandom rng (SecureRandom.))

(defn- rand-token ^String [^long n]
  (let [chars "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
        sb    (StringBuilder. (int n))]
    (dotimes [_ n]
      (.append sb (.charAt chars (.nextInt rng (.length chars)))))
    (.toString sb)))

(defn- send-udp!
  [^DatagramSocket sock ^InetAddress addr ^long port ^bytes data]
  (.send sock (DatagramPacket. data (alength data) addr (int port))))

(defn- peer-key ^String [^InetAddress addr ^long port]
  (str (.getHostAddress addr) ":" port))

(defn- start-whep-sender!
  "Virtual Thread subscribing to srs.core.hub and sending SRTP-encrypted H.264 RTP packets to browser."
  [^DatagramSocket sock hub session]
  (let [{:keys [sinfo client-id peer-addr peer-port h264-pt ssrc running? outbound-srtp]} session
        {:keys [^LinkedBlockingQueue queue]} (hub/subscribe! hub sinfo client-id)]
    (hub/update-client! hub client-id {:type "rtc-play" :app (:app sinfo) :stream (:name sinfo)})
    (Thread/startVirtualThread
     (fn []
       (let [avc-cfg  (volatile! nil)
             base-ts  (volatile! nil)
             seq-atom (atom (rand-int 0x7FFF))
             pkt-ctx  {:pt h264-pt :ssrc ssrc :seq-atom seq-atom}]
         (try
           (while @running?
             (let [pkt (.poll queue 200 TimeUnit/MILLISECONDS)]
               (cond
                 (nil? pkt) nil
                 (= :unpublish (:event pkt)) (reset! running? false)
                 :else
                 (let [mtype (long (:message-type-id pkt))
                       ^bytes pay (:payload pkt)]
                   (cond
                     (gop/video-seq-header? pkt)
                     (when-let [cfg (ts-mux/parse-avc-config pay)]
                       (vreset! avc-cfg cfg))

                     (and (= mtype proto/msg-video) @avc-cfg)
                     (let [raw-ts (long (or (:timestamp pkt) 0))
                           _      (when (nil? @base-ts) (vreset! base-ts raw-ts))
                           rel-ms (max 0 (- raw-ts ^long @base-ts))
                           kf?    (gop/video-keyframe? pkt)
                           rtps   (rtp-h264/packetize-avc-frame! pkt-ctx @avc-cfg pay rel-ms kf?)
                           srtp-c @outbound-srtp]
                       (when srtp-c
                         (doseq [^bytes rtp rtps]
                           (let [enc (srtp/protect-rtp srtp-c rtp)]
                             (send-udp! sock @peer-addr (long @peer-port) enc))))))))))
           (catch Exception _ nil)
           (finally
             (reset! running? false)
             (hub/unsubscribe! hub (:stream-key sinfo) client-id)
             (hub/unregister-client! hub client-id))))))))

(defn- cleanup-session!
  [hub ^ConcurrentHashMap by-ufrag ^ConcurrentHashMap by-peer sess]
  (when sess
    (reset! (:running? sess) false)
    (.remove by-ufrag (:ice-ufrag sess))
    (when (and @(:peer-addr sess) @(:peer-port sess))
      (.remove by-peer (peer-key @(:peer-addr sess) (long @(:peer-port sess)))))
    (when (= :publish (:mode sess))
      (hub/publish-stop! hub (get-in sess [:sinfo :stream-key]) (:client-id sess))
      (hub/unregister-client! hub (:client-id sess)))))

(defn create-session!
  "Create a WebRTC WHEP (:play) or WHIP (:publish) session from a browser SDP Offer.
   Returns {:answer-sdp :session-id :ice-ufrag}."
  [rtc-srv {:keys [mode app stream offer-sdp]}]
  (let [{:keys [hub cert-bundle candidate-ip port by-ufrag]} rtc-srv
        parsed    (sdp/parse-offer offer-sdp)
        ufrag     (rand-token 8)
        pwd       (rand-token 24)
        ssrc      (+ 0x10000000 (.nextInt rng 0x6FFFFFFF))
        sinfo     {:app app :name stream :stream-key (str "/" app "/" stream)}
        client-id (hub/register-client! hub {:ip "webrtc" :port 0})
        sess      {:mode          mode
                   :sinfo         sinfo
                   :client-id     client-id
                   :ice-ufrag     ufrag
                   :ice-pwd       pwd
                   :h264-pt       (:h264-pt parsed)
                   :ssrc          ssrc
                   :peer-addr     (atom nil)
                   :peer-port     (atom nil)
                   :dtls-q        (LinkedBlockingQueue. 128)
                   :dtls-started? (atom false)
                   :inbound-srtp  (atom nil)
                   :outbound-srtp (atom nil)
                   :depacketizer  (when (= mode :publish) (rtp-h264/create-depacketizer))
                   :running?      (atom true)}
        answer    (sdp/build-answer {:mode           mode
                                     :video-mid      (:video-mid parsed)
                                     :h264-pt        (:h264-pt parsed)
                                     :h264-fmtp      (:h264-fmtp parsed)
                                     :ice-ufrag      ufrag
                                     :ice-pwd        pwd
                                     :fingerprint    (:fingerprint cert-bundle)
                                     :candidate-ip   candidate-ip
                                     :candidate-port port
                                     :ssrc           ssrc})]
    (.put ^ConcurrentHashMap by-ufrag ufrag sess)
    {:answer-sdp answer
     :session-id ufrag
     :ice-ufrag  ufrag}))

(defn start-rtc-server!
  "Start the WebRTC ICE-Lite + DTLS-SRTP + RTP UDP server on `:rtc-port` (default 8000)."
  [hub cfg]
  (let [raw-port (if (contains? cfg :rtc-port) (:rtc-port cfg) 8000)]
    (when (and (some? raw-port) (>= (long raw-port) 0))
      (let [port         (long raw-port)
            cand-ip      (or (:rtc-candidate-ip cfg) "127.0.0.1")
            cert-bundle  (dtls/generate-cert-bundle!)
            sock         (DatagramSocket. (int port))
            local-port   (.getLocalPort sock)
            running?     (atom true)
            by-ufrag     (ConcurrentHashMap.)
            by-peer      (ConcurrentHashMap.)]
        (.setReceiveBufferSize sock (* 2 1024 1024))
        (.setSendBufferSize sock (* 2 1024 1024))
        (Thread/startVirtualThread
         (fn []
           (let [buf (byte-array 2048)]
             (while @running?
               (try
                 (let [dp        (DatagramPacket. buf (alength buf))
                       _         (.receive sock dp)
                       len       (.getLength dp)
                       data      (.getData dp)
                       peer-addr (.getAddress dp)
                       peer-port (.getPort dp)
                       pkey      (peer-key peer-addr peer-port)]
                   (cond
                     ;; 1. STUN Binding Request (ICE-Lite connectivity check)
                     (stun/stun-packet? data len)
                     (when-let [st (stun/parse-stun data len)]
                       (when (= stun/msg-binding-request (:msg-type st))
                         (let [ufrag (when-let [u (:username st)] (first (str/split u #":" 2)))
                               sess  (or (when ufrag (.get by-ufrag ufrag))
                                         (.get by-peer pkey))]
                           (when sess
                             (reset! (:peer-addr sess) peer-addr)
                             (reset! (:peer-port sess) peer-port)
                             (.put by-peer pkey sess)
                             (send-udp! sock peer-addr peer-port
                                        (stun/build-binding-response
                                         (:txn-id st) peer-addr peer-port (:ice-pwd sess)))))))

                     ;; 2. DTLS 1.2 + use_srtp Handshake
                     (dtls/dtls-packet? data len)
                     (when-let [sess (.get by-peer pkey)]
                       (.offer ^LinkedBlockingQueue (:dtls-q sess) (Arrays/copyOf data len))
                       (when (compare-and-set! (:dtls-started? sess) false true)
                         (Thread/startVirtualThread
                          (fn []
                            (try
                              (let [keys-map (dtls/run-dtls-server-handshake!
                                              cert-bundle
                                              (:dtls-q sess)
                                              (fn [^bytes out]
                                                (send-udp! sock peer-addr peer-port out)))]
                                (when (map? keys-map)
                                  (if (= :play (:mode sess))
                                    (do
                                      (reset! (:inbound-srtp sess) (:inbound-srtp keys-map))
                                      (reset! (:outbound-srtp sess) (:outbound-srtp keys-map))
                                      (println (format "[WebRTC] WHEP player DTLS-SRTP ready: %s (%s)"
                                                       (get-in sess [:sinfo :stream-key]) pkey))
                                      (start-whep-sender! sock hub sess))
                                    (do
                                      ;; Claim hub stream BEFORE enabling inbound SRTP so first IDR + SPS/PPS is never missed!
                                      (hub/publish-start! hub (:sinfo sess) (:client-id sess))
                                      (hub/update-client! hub (:client-id sess)
                                                          {:type   "rtc-publish"
                                                           :app    (get-in sess [:sinfo :app])
                                                           :stream (get-in sess [:sinfo :name])})
                                      (reset! (:inbound-srtp sess) (:inbound-srtp keys-map))
                                      (reset! (:outbound-srtp sess) (:outbound-srtp keys-map))
                                      (println (format "[WebRTC] WHIP publisher DTLS-SRTP ready: %s (%s)"
                                                       (get-in sess [:sinfo :stream-key]) pkey))))))
                              (catch Exception e
                                (println "[WebRTC] DTLS handshake error:" (.getMessage e))
                                (cleanup-session! hub by-ufrag by-peer sess)))))))

                     ;; 3. Incoming SRTP Media (WHIP Publish: Browser -> Hub)
                     (and (rtp-h264/rtp-packet? data len) (not (rtp-h264/rtcp-packet? data len)))
                     (when-let [sess (.get by-peer pkey)]
                       (when (and (= :publish (:mode sess)) @(:inbound-srtp sess))
                         (when-let [plain (srtp/unprotect-rtp @(:inbound-srtp sess) data len)]
                           (let [flvs (rtp-h264/depacketize-rtp! (:depacketizer sess) plain)]
                             (doseq [mp flvs]
                               (hub/broadcast! hub (get-in sess [:sinfo :stream-key]) mp))))))))
                 (catch SocketException _ (reset! running? false))
                 (catch Exception _ nil))))))
        {:hub          hub
         :port         local-port
         :candidate-ip cand-ip
         :cert-bundle  cert-bundle
         :by-ufrag     by-ufrag
         :by-peer      by-peer
         :stop!        (fn []
                         (reset! running? false)
                         (doseq [s (vals by-ufrag)]
                           (cleanup-session! hub by-ufrag by-peer s))
                         (try (.close sock) (catch Exception _ nil)))}))))
