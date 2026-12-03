(ns srs.srt.client
  "Pure Clojure SRT v1.5 UDP Publish Client (zero libsrt dependency).
   Performs SRT v5 Induction -> Conclusion handshake, muxes FLV/RTMP AVC/AAC tags into
   188-byte MPEG-TS packed 7-per-packet (1316 bytes) over SRT UDP, handles NAK ARQ
   retransmissions, and measures live UDP RTT & NAK packet loss for ABR/DBR control!"
  (:require [srs.core.gop-cache :as gop]
            [srs.hls.ts-muxer :as ts-mux]
            [srs.rtmp.protocol :as proto]
            [srs.srt.protocol :as srt])
  (:import [java.io ByteArrayOutputStream]
           [java.net DatagramPacket DatagramSocket InetAddress SocketTimeoutException]
           [java.util.concurrent ConcurrentHashMap]
           [java.util.concurrent.atomic AtomicInteger AtomicLong]))

(set! *warn-on-reflection* true)

(defn- now-us ^long [^long start-ns]
  (bit-and 0xFFFFFFFF (quot (- (System/nanoTime) start-ns) 1000)))

(defn- send-udp!
  [^DatagramSocket sock ^InetAddress addr ^long port ^bytes data]
  (.send sock (DatagramPacket. data (alength data) addr (int port))))

(defn connect-publish!
  "Connect to an SRT server (e.g. srt://127.0.0.1:10080?streamid=#!::r=live/srt,m=publish)
   via SRT v5 Induction -> Conclusion handshake. Returns an SRT publish client map
   compatible with send-tag!, telemetry, and close!."
  [^String url]
  (let [{:keys [host port streamid latency]} (srt/parse-srt-url url)
        addr      (InetAddress/getByName host)
        sock      (DatagramSocket.)
        start-ns  (System/nanoTime)
        my-sockid (+ 0x20000 (rand-int 0x5FFFF))
        init-seq  (inc (rand-int 0x0FFFFFFF))
        rx-buf    (byte-array 2048)]
    (.setSoTimeout sock 3000)
    (.setSendBufferSize sock (* 1024 1024))
    (.setReceiveBufferSize sock (* 1024 1024))
    (try
      ;; 1. Induction
      (send-udp! sock addr port
                 (srt/encode-handshake {:version    4
                                        :ext-field  2
                                        :init-seq   init-seq
                                        :hs-type    srt/hs-type-induction
                                        :src-sockid my-sockid
                                        :timestamp  (now-us start-ns)}))
      (let [dp1 (DatagramPacket. rx-buf (alength rx-buf))
            _   (.receive sock dp1)
            ind (srt/decode-packet (.getData dp1) (.getLength dp1))]
        (when-not (and (= :control (:kind ind)) (= srt/ctrl-handshake (:ctrl-type ind)))
          (throw (ex-info "SRT Induction failed" {:resp ind})))
        ;; 2. Conclusion with HSREQ + StreamID
        (send-udp! sock addr port
                   (srt/encode-handshake {:version     5
                                          :ext-field   5 ;; HSREQ(1) | CONFIG/SID(4)
                                          :init-seq    init-seq
                                          :hs-type     srt/hs-type-conclusion
                                          :src-sockid  my-sockid
                                          :syn-cookie  (:syn-cookie ind)
                                          :dest-sockid (:src-sockid ind)
                                          :timestamp   (now-us start-ns)
                                          :hs-ext-type srt/hs-ext-hsreq
                                          :latency     latency
                                          :stream-id   streamid}))
        (let [dp2  (DatagramPacket. rx-buf (alength rx-buf))
              _    (.receive sock dp2)
              conc (srt/decode-packet (.getData dp2) (.getLength dp2))]
          (when-not (and (= :control (:kind conc)) (= srt/ctrl-handshake (:ctrl-type conc)))
            (throw (ex-info "SRT Conclusion failed" {:resp conc})))
          (.setSoTimeout sock 200)
          (let [peer-sockid (:src-sockid conc)
                running?    (atom true)
                send-seq    (AtomicInteger. (int init-seq))
                send-msg    (AtomicInteger. 1)
                send-buf    (ConcurrentHashMap.)
                stats       (atom {:rtt-ms       0
                                   :nak-count    0
                                   :retransmits  0
                                   :acks-rx      0
                                   :last-nak-cnt 0})
                avc-cfg     (atom nil)
                aac-cfg     (atom nil)
                cc-pat      (AtomicInteger. 0)
                cc-pmt      (AtomicInteger. 0)
                cc-vid      (AtomicInteger. 0)
                cc-aud      (AtomicInteger. 0)
                base-ts     (atom nil)
                ts-acc      (ByteArrayOutputStream.)
                tx-lock     (Object.)
                ;; Background receiver for server ACK (reply ACKACK + track RTT) & NAK (retransmit!)
                rx-thread
                (Thread/startVirtualThread
                 (fn []
                   (let [b (byte-array 2048)]
                     (while @running?
                       (try
                         (let [dp (DatagramPacket. b (alength b))]
                           (.receive sock dp)
                           (when-let [p (srt/decode-packet (.getData dp) (.getLength dp))]
                             (when (= :control (:kind p))
                               (cond
                                 (= srt/ctrl-ack (:ctrl-type p))
                                 (do
                                   (send-udp! sock addr port
                                              (srt/encode-ackack {:ack-no      (:type-info p)
                                                                  :timestamp   (now-us start-ns)
                                                                  :dest-sockid peer-sockid}))
                                   (swap! stats (fn [st]
                                                  (-> st
                                                      (update :acks-rx inc)
                                                      (assoc :rtt-ms (quot (long (or (:rtt-us p) 1000)) 1000))))))

                                 (= srt/ctrl-nak (:ctrl-type p))
                                 (let [losses (:losses p)]
                                   (swap! stats update :nak-count + (count losses))
                                   (doseq [s losses]
                                     (when-let [^bytes orig (.get send-buf (int s))]
                                       (send-udp! sock addr port orig)
                                       (swap! stats update :retransmits inc))))

                                 (= srt/ctrl-shutdown (:ctrl-type p))
                                 (reset! running? false)))))
                         (catch SocketTimeoutException _ nil)
                         (catch Exception _ nil))))))]
            {:protocol    :srt
             :url         url
             :sock        sock
             :addr        addr
             :port        port
             :peer-sockid peer-sockid
             :start-ns    start-ns
             :running?    running?
             :send-seq    send-seq
             :send-msg    send-msg
             :send-buf    send-buf
             :stats       stats
             :avc-cfg     avc-cfg
             :aac-cfg     aac-cfg
             :cc-pat      cc-pat
             :cc-pmt      cc-pmt
             :cc-vid      cc-vid
             :cc-aud      cc-aud
             :base-ts     base-ts
             :ts-acc      ts-acc
             :tx-lock     tx-lock
             :rx-thread   rx-thread
             :close!      (fn []
                            (when @running?
                              (reset! running? false)
                              (try
                                (send-udp! sock addr port
                                           (srt/encode-simple-ctrl srt/ctrl-shutdown (now-us start-ns) peer-sockid))
                                (catch Exception _ nil))
                              (try (.close sock) (catch Exception _ nil))))})))
      (catch Exception e
        (try (.close sock) (catch Exception _ nil))
        (throw e)))))

(defn- flush-ts-chunks!
  [{:keys [sock addr port peer-sockid start-ns send-seq send-msg send-buf ^ByteArrayOutputStream ts-acc]}
   ^bytes ts-bytes]
  (.write ts-acc ts-bytes 0 (alength ts-bytes))
  (loop [bytes-sent 0]
    (if (>= (.size ts-acc) 1316)
      (let [all   (.toByteArray ts-acc)
            chunk (byte-array 1316)
            rem-n (- (alength all) 1316)]
        (System/arraycopy all 0 chunk 0 1316)
        (.reset ts-acc)
        (when (pos? rem-n)
          (.write ts-acc all 1316 rem-n))
        (let [seq-n (bit-and 0x7FFFFFFF (.getAndIncrement ^AtomicInteger send-seq))
              msg-n (bit-and 0x03FFFFFF (.getAndIncrement ^AtomicInteger send-msg))
              pkt   (srt/encode-data-packet {:seq         seq-n
                                             :msg-no      msg-n
                                             :rexmit?     false
                                             :timestamp   (now-us start-ns)
                                             :dest-sockid peer-sockid
                                             :payload     chunk})]
          (.put ^ConcurrentHashMap send-buf (int seq-n) pkt)
          (when (> (.size ^ConcurrentHashMap send-buf) 2048)
            (.remove ^ConcurrentHashMap send-buf (int (bit-and 0x7FFFFFFF (- seq-n 2048)))))
          (send-udp! sock addr port pkt)
          (recur (+ bytes-sent (alength pkt)))))
      bytes-sent)))

(defn send-tag!
  "Mux an FLV/RTMP media packet {:message-type-id :timestamp :payload} into MPEG-TS and send over SRT UDP.
   Returns bytes transmitted."
  [{:keys [avc-cfg aac-cfg cc-pat cc-pmt cc-vid cc-aud base-ts tx-lock] :as client}
   {:keys [message-type-id timestamp ^bytes payload] :as pkt}]
  (locking tx-lock
    (let [mtype (long message-type-id)]
      (cond
        (gop/video-seq-header? pkt)
        (do (when-let [cfg (ts-mux/parse-avc-config payload)]
              (reset! avc-cfg cfg))
            0)

        (gop/audio-seq-header? pkt)
        (do (when-let [cfg (ts-mux/parse-aac-config payload)]
              (reset! aac-cfg cfg))
            0)

        (and (= mtype proto/msg-video) @avc-cfg)
        (let [raw-ts (long (or timestamp 0))
              _      (when (nil? @base-ts) (reset! base-ts raw-ts))
              dts    (* (max 0 (- raw-ts (long @base-ts))) 90)
              cts    (* (ts-mux/read-avc-cts payload) 90)
              kf?    (gop/video-keyframe? pkt)
              bos    (ByteArrayOutputStream.)]
          (when kf?
            (let [^bytes pat (ts-mux/build-pat-packet (bit-and (.getAndIncrement ^AtomicInteger cc-pat) 0x0F))
                  ^bytes pmt (ts-mux/build-pmt-packet (bit-and (.getAndIncrement ^AtomicInteger cc-pmt) 0x0F)
                                                      ts-mux/stream-type-avc)]
              (.write bos pat 0 (alength pat))
              (.write bos pmt 0 (alength pmt))))
          (if-let [annex-b (ts-mux/avc-rtmp->annex-b payload @avc-cfg kf?)]
            (let [pes (ts-mux/build-pes 0xE0 annex-b (+ dts cts) dts true)
                  ncc (ts-mux/packetize-pes! bos ts-mux/pid-video (.get ^AtomicInteger cc-vid) pes kf? dts)]
              (.set ^AtomicInteger cc-vid (int ncc))
              (flush-ts-chunks! client (.toByteArray bos)))
            0))

        (and (= mtype proto/msg-audio) @aac-cfg)
        (let [raw-ts (long (or timestamp 0))
              _      (when (nil? @base-ts) (reset! base-ts raw-ts))
              pts    (* (max 0 (- raw-ts (long @base-ts))) 90)
              bos    (ByteArrayOutputStream.)]
          (if-let [adts (ts-mux/aac-rtmp->adts payload @aac-cfg)]
            (let [pes (ts-mux/build-pes 0xC0 adts pts pts false)
                  ncc (ts-mux/packetize-pes! bos ts-mux/pid-audio (.get ^AtomicInteger cc-aud) pes false 0)]
              (.set ^AtomicInteger cc-aud (int ncc))
              (flush-ts-chunks! client (.toByteArray bos)))
            0))

        :else 0))))

(defn telemetry
  "Return live SRT UDP RTT (ms), NAK loss count, and retransmit stats for ABR/DBR congestion detection."
  [{:keys [stats]}]
  (let [st       @stats
        naks     (long (:nak-count st))
        new-nak? (> naks (long (:last-nak-cnt st)))]
    (when new-nak?
      (swap! stats assoc :last-nak-cnt naks))
    {:rtt-ms      (:rtt-ms st)
     :nak-count   naks
     :retransmits (:retransmits st)
     :acks-rx     (:acks-rx st)
     :congested?  (or new-nak? (>= (long (:rtt-ms st)) 150))}))
