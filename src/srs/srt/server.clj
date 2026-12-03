(ns srs.srt.server
  "Pure Clojure SRT v1.5 UDP Server (zero libsrt dependency).
   Compatible with OBS, FFmpeg (libsrt), and srs.srt.client!
   - Publish mode (streamid=#!::r=live/stream,m=publish):
       SRT UDP -> MPEG-TS Demuxer -> srs.core.hub (playable on RTMP, HTTP-FLV, HLS, SRT!)
   - Play mode (streamid=#!::r=live/stream,m=request):
       srs.core.hub -> MPEG-TS Muxer -> 1316-byte SRT UDP packets with NAK ARQ retransmission."
  (:require [srs.core.gop-cache :as gop]
            [srs.core.hub :as hub]
            [srs.hls.ts-muxer :as ts-mux]
            [srs.rtmp.protocol :as proto]
            [srs.srt.protocol :as srt]
            [srs.srt.ts-demuxer :as ts-demux])
  (:import [java.io ByteArrayOutputStream]
           [java.net DatagramPacket DatagramSocket InetAddress SocketException]
           [java.util.concurrent ConcurrentHashMap LinkedBlockingQueue TimeUnit]
           [java.util.concurrent.atomic AtomicInteger]))

(set! *warn-on-reflection* true)

(def ^:private ^AtomicInteger next-sock-id (AtomicInteger. 0x10000))

(defn- now-us ^long [^long start-ns]
  (bit-and 0xFFFFFFFF (quot (- (System/nanoTime) start-ns) 1000)))

(defn- send-udp!
  [^DatagramSocket sock ^InetAddress addr ^long port ^bytes data]
  (let [dp (DatagramPacket. data (alength data) addr (int port))]
    (.send sock dp)))

(defn- compute-cookie ^long [^InetAddress addr ^long port]
  (bit-and 0x7FFFFFFF (bit-xor (.hashCode addr) (* port 2654435761))))

(defn- start-srt-player-loop!
  "Background Virtual Thread reading FLV/RTMP packets from hub queue, muxing to 188-byte MPEG-TS,
   chunking into 1316-byte SRT Data packets, and storing them in the NAK retransmit ring."
  [^DatagramSocket sock hub session]
  (let [{:keys [sinfo client-id peer-addr peer-port peer-sockid start-ns running?
                send-buf send-seq send-msg]} session
        {:keys [^LinkedBlockingQueue queue]} (hub/subscribe! hub sinfo client-id)]
    (hub/update-client! hub client-id {:type "srt-play" :app (:app sinfo) :stream (:name sinfo)})
    (Thread/startVirtualThread
     (fn []
       (let [avc-cfg   (volatile! nil)
             aac-cfg   (volatile! nil)
             cc-pat    (volatile! 0)
             cc-pmt    (volatile! 0)
             cc-vid    (volatile! 0)
             cc-aud    (volatile! 0)
             base-ts   (volatile! nil)
             ts-acc    (ByteArrayOutputStream.)
             emit-ts!  (fn [^bytes ts-bytes]
                         (.write ts-acc ts-bytes 0 (alength ts-bytes))
                         (while (>= (.size ts-acc) 1316)
                           (let [all   (.toByteArray ts-acc)
                                 chunk (byte-array 1316)
                                 rem-n (- (alength all) 1316)]
                             (System/arraycopy all 0 chunk 0 1316)
                             (.reset ts-acc)
                             (when (pos? rem-n)
                               (.write ts-acc all 1316 rem-n))
                             (let [seq-n (bit-and 0x7FFFFFFF (.getAndIncrement ^AtomicInteger send-seq))
                                   msg-n (bit-and 0x03FFFFFF (.getAndIncrement ^AtomicInteger send-msg))
                                   pkt   (srt/encode-data-packet
                                          {:seq         seq-n
                                           :msg-no      msg-n
                                           :rexmit?     false
                                           :timestamp   (now-us start-ns)
                                           :dest-sockid peer-sockid
                                           :payload     chunk})]
                               (.put ^ConcurrentHashMap send-buf (int seq-n) pkt)
                               (when (> (.size ^ConcurrentHashMap send-buf) 2048)
                                 (.remove ^ConcurrentHashMap send-buf (int (bit-and 0x7FFFFFFF (- seq-n 2048)))))
                               (send-udp! sock peer-addr peer-port pkt)))))]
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

                     (gop/audio-seq-header? pkt)
                     (when-let [cfg (ts-mux/parse-aac-config pay)]
                       (vreset! aac-cfg cfg))

                     (and (= mtype proto/msg-video) @avc-cfg)
                     (let [raw-ts (long (or (:timestamp pkt) 0))
                           _      (when (nil? @base-ts) (vreset! base-ts raw-ts))
                           dts    (* (max 0 (- raw-ts ^long @base-ts)) 90)
                           cts    (* (ts-mux/read-avc-cts pay) 90)
                           kf?    (gop/video-keyframe? pkt)
                           bos    (ByteArrayOutputStream.)]
                       (when kf?
                         (let [^bytes pat (ts-mux/build-pat-packet @cc-pat)
                               ^bytes pmt (ts-mux/build-pmt-packet @cc-pmt ts-mux/stream-type-avc)]
                           (.write bos pat 0 (alength pat))
                           (vswap! cc-pat #(bit-and (inc ^long %) 0x0F))
                           (.write bos pmt 0 (alength pmt))
                           (vswap! cc-pmt #(bit-and (inc ^long %) 0x0F))))
                       (when-let [annex-b (ts-mux/avc-rtmp->annex-b pay @avc-cfg kf?)]
                         (let [pes (ts-mux/build-pes 0xE0 annex-b (+ dts cts) dts true)
                               ncc (ts-mux/packetize-pes! bos ts-mux/pid-video @cc-vid pes kf? dts)]
                           (vreset! cc-vid ncc)
                           (emit-ts! (.toByteArray bos)))))

                     (and (= mtype proto/msg-audio) @aac-cfg)
                     (let [raw-ts (long (or (:timestamp pkt) 0))
                           _      (when (nil? @base-ts) (vreset! base-ts raw-ts))
                           pts    (* (max 0 (- raw-ts ^long @base-ts)) 90)
                           bos    (ByteArrayOutputStream.)]
                       (when-let [adts (ts-mux/aac-rtmp->adts pay @aac-cfg)]
                         (let [pes (ts-mux/build-pes 0xC0 adts pts pts false)
                               ncc (ts-mux/packetize-pes! bos ts-mux/pid-audio @cc-aud pes false 0)]
                           (vreset! cc-aud ncc)
                           (emit-ts! (.toByteArray bos))))))))))
           (catch Exception _ nil)
           (finally
             (reset! running? false)
             (hub/unsubscribe! hub (:stream-key sinfo) client-id)
             (hub/unregister-client! hub client-id))))))))

(defn- cleanup-session!
  [hub ^ConcurrentHashMap sessions sock-id]
  (when-let [sess (.remove sessions (int sock-id))]
    (reset! (:running? sess) false)
    (when (= :publish (:mode sess))
      (hub/publish-stop! hub (get-in sess [:sinfo :stream-key]) (:client-id sess))
      (hub/unregister-client! hub (:client-id sess)))))

(defn start-srt-server!
  "Start the pure Clojure SRT v1.5 UDP server on `:srt-port` (0 = ephemeral, nil/neg = disabled)."
  [hub cfg]
  (let [raw-port (if (contains? cfg :srt-port) (:srt-port cfg) 10080)]
    (when (and (some? raw-port) (>= (long raw-port) 0))
      (let [port       (long raw-port)
            sock       (DatagramSocket. (int port))
            local-port (.getLocalPort sock)
            running?   (atom true)
            start-ns   (System/nanoTime)
            sessions   (ConcurrentHashMap.)]
        (.setReceiveBufferSize sock (* 2 1024 1024))
        (.setSendBufferSize sock (* 2 1024 1024))
        (Thread/startVirtualThread
         (fn []
           (let [buf (byte-array 2048)]
             (while @running?
               (try
                 (let [dp (DatagramPacket. buf (alength buf))]
                   (.receive sock dp)
                   (when-let [pkt (srt/decode-packet (.getData dp) (.getLength dp))]
                     (let [peer-addr (.getAddress dp)
                           peer-port (.getPort dp)
                           ts-now    (now-us start-ns)]
                       (cond
                         ;; 1. HANDSHAKE (Induction & Conclusion)
                         (and (= :control (:kind pkt)) (= srt/ctrl-handshake (:ctrl-type pkt)))
                         (let [hs-type (:hs-type pkt)]
                           (cond
                             ;; Induction: reply with v5, ext-field=0x4A17, syn-cookie
                             (= hs-type srt/hs-type-induction)
                             (let [cookie (compute-cookie peer-addr peer-port)
                                   resp   (srt/encode-handshake
                                           {:version     5
                                            :ext-field   srt/srt-magic-code
                                            :init-seq    (:init-seq pkt)
                                            :mtu         (min (long (:mtu pkt)) srt/default-mtu)
                                            :flow-win    (min (long (:flow-win pkt)) srt/default-flow-win)
                                            :hs-type     srt/hs-type-induction
                                            :src-sockid  (:src-sockid pkt)
                                            :syn-cookie  cookie
                                            :dest-sockid (:src-sockid pkt)
                                            :timestamp   ts-now})]
                               (send-udp! sock peer-addr peer-port resp))

                             ;; Conclusion: create session, reply with HSRSP
                             (= hs-type srt/hs-type-conclusion)
                             (let [sid-str     (get-in pkt [:extensions :stream-id] "#!::r=live/srt,m=publish")
                                   sinfo       (srt/parse-stream-id sid-str)
                                   srv-sockid  (.getAndIncrement next-sock-id)
                                   peer-sockid (:src-sockid pkt)
                                   req-lat     (or (get-in pkt [:extensions :hsreq :rcv-latency]) srt/default-latency)
                                   neg-lat     (max (long req-lat) srt/default-latency)
                                   client-id   (hub/register-client! hub {:ip (.getHostAddress peer-addr) :port peer-port})
                                   sess        {:sock-id     srv-sockid
                                                :peer-sockid peer-sockid
                                                :peer-addr   peer-addr
                                                :peer-port   peer-port
                                                :mode        (:mode sinfo)
                                                :sinfo       sinfo
                                                :client-id   client-id
                                                :start-ns    start-ns
                                                :running?    (atom true)
                                                :demuxer     (when (= :publish (:mode sinfo)) (ts-demux/create-demuxer))
                                                :ack-no      (AtomicInteger. 1)
                                                :last-seq    (atom (dec (long (:init-seq pkt))))
                                                :pkt-count   (AtomicInteger. 0)
                                                :send-seq    (AtomicInteger. (int (:init-seq pkt)))
                                                :send-msg    (AtomicInteger. 1)
                                                :send-buf    (ConcurrentHashMap.)}
                                   resp        (srt/encode-handshake
                                                {:version     5
                                                 :ext-field   1 ;; HSREQ/HSRSP bit
                                                 :init-seq    (:init-seq pkt)
                                                 :mtu         (min (long (:mtu pkt)) srt/default-mtu)
                                                 :flow-win    (min (long (:flow-win pkt)) srt/default-flow-win)
                                                 :hs-type     srt/hs-type-conclusion
                                                 :src-sockid  srv-sockid
                                                 :syn-cookie  (:syn-cookie pkt)
                                                 :dest-sockid peer-sockid
                                                 :timestamp   ts-now
                                                 :hs-ext-type srt/hs-ext-hsrsp
                                                 :latency     neg-lat})]
                               (.put sessions (int srv-sockid) sess)
                               (send-udp! sock peer-addr peer-port resp)
                               (if (= :publish (:mode sinfo))
                                 (do
                                   (hub/publish-start! hub sinfo client-id)
                                   (hub/update-client! hub client-id {:type "srt-publish" :app (:app sinfo) :stream (:name sinfo)})
                                   (println (format "[SRT] Publisher connected: %s (sock=%d, lat=%dms)"
                                                    (:stream-key sinfo) srv-sockid neg-lat)))
                                 (do
                                   (println (format "[SRT] Player connected: %s (sock=%d, lat=%dms)"
                                                    (:stream-key sinfo) srv-sockid neg-lat))
                                   (start-srt-player-loop! sock hub sess))))))

                         ;; 2. DATA PACKET (SRT Publisher -> MPEG-TS Demuxer -> Hub)
                         (= :data (:kind pkt))
                         (when-let [sess (.get sessions (int (:dest-sockid pkt)))]
                           (when (= :publish (:mode sess))
                             (let [seq-n (long (:seq pkt))
                                   prev  (long @(:last-seq sess))
                                   gap   (- seq-n prev)]
                               ;; Detect sequence gap -> send NAK for ARQ recovery
                               (when (and (> gap 1) (< gap 32))
                                 (let [missing (vec (range (inc prev) seq-n))]
                                   (send-udp! sock peer-addr peer-port
                                              (srt/encode-nak {:losses      missing
                                                               :timestamp   ts-now
                                                               :dest-sockid (:peer-sockid sess)}))))
                               (when (> seq-n prev)
                                 (reset! (:last-seq sess) seq-n))
                               ;; Demux 188-byte MPEG-TS payload and broadcast to Hub!
                               (let [media-pkts (ts-demux/feed-ts-bytes! (:demuxer sess) (:payload pkt))]
                                 (doseq [mp media-pkts]
                                   (hub/broadcast! hub (get-in sess [:sinfo :stream-key]) mp)))
                               ;; Periodic ACK every 16 packets (keeps libsrt flow window open & feeds RTT!)
                               (when (zero? (mod (.incrementAndGet ^AtomicInteger (:pkt-count sess)) 16))
                                 (let [ack-no (.getAndIncrement ^AtomicInteger (:ack-no sess))]
                                   (send-udp! sock peer-addr peer-port
                                              (srt/encode-ack {:ack-no      ack-no
                                                               :ack-seq     (inc (long @(:last-seq sess)))
                                                               :timestamp   ts-now
                                                               :dest-sockid (:peer-sockid sess)})))))))

                         ;; 3. CONTROL: ACK (from SRT Player) -> Reply ACKACK
                         (and (= :control (:kind pkt)) (= srt/ctrl-ack (:ctrl-type pkt)))
                         (when-let [sess (.get sessions (int (:dest-sockid pkt)))]
                           (send-udp! sock peer-addr peer-port
                                      (srt/encode-ackack {:ack-no      (:type-info pkt)
                                                          :timestamp   ts-now
                                                          :dest-sockid (:peer-sockid sess)})))

                         ;; 4. CONTROL: NAK (from SRT Player) -> Retransmit from send-buf
                         (and (= :control (:kind pkt)) (= srt/ctrl-nak (:ctrl-type pkt)))
                         (when-let [sess (.get sessions (int (:dest-sockid pkt)))]
                           (doseq [loss-seq (:losses pkt)]
                             (when-let [^bytes orig (.get ^ConcurrentHashMap (:send-buf sess) (int loss-seq))]
                               (send-udp! sock peer-addr peer-port orig))))

                         ;; 5. CONTROL: KEEPALIVE -> Echo Keepalive
                         (and (= :control (:kind pkt)) (= srt/ctrl-keepalive (:ctrl-type pkt)))
                         (when-let [sess (.get sessions (int (:dest-sockid pkt)))]
                           (send-udp! sock peer-addr peer-port
                                      (srt/encode-simple-ctrl srt/ctrl-keepalive ts-now (:peer-sockid sess))))

                         ;; 6. CONTROL: SHUTDOWN -> Clean up session
                         (and (= :control (:kind pkt)) (= srt/ctrl-shutdown (:ctrl-type pkt)))
                         (cleanup-session! hub sessions (:dest-sockid pkt))))))
                 (catch SocketException _ (reset! running? false))
                 (catch Exception _ nil))))))
        {:port  local-port
         :stop! (fn []
                  (reset! running? false)
                  (doseq [sid (keys sessions)]
                    (cleanup-session! hub sessions sid))
                  (try (.close sock) (catch Exception _ nil)))}))))
