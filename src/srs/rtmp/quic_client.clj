(ns srs.rtmp.quic-client
  "Pure JVM RTMP-over-QUIC Publish Client (Tencent Cloud Live QUIC Ingest style).
   Connects over RFC 9000 QUIC TLS 1.3 (ALPN 'rtmp', default UDP port 443), opens a
   bidirectional QUIC stream, completes standard RTMP 1.0 handshake + publish commands,
   and exposes zero-RTT local QUIC congestion/RTT telemetry via (:quic-stats client).
   Drop-in compatible with srs.rtmp.client/send-* and srs.publisher.sender!"
  (:require [clojure.string :as str]
            [srs.rtmp.chunk :as chunk]
            [srs.rtmp.handshake :as handshake]
            [srs.rtmp.protocol :as proto])
  (:import [java.io BufferedInputStream BufferedOutputStream DataInputStream DataOutputStream]
           [java.net URI]
           [java.time Duration]
           [tech.kwik.core QuicClientConnection QuicStream Statistics]
           [tech.kwik.core.log NullLogger]))

(set! *warn-on-reflection* true)

(defn parse-rtmpq-url
  "Parse 'rtmpq://host[:port]/app/stream[?query]' or 'quic://...' (default UDP port 443)."
  [^String url]
  (let [uri    (URI/create url)
        scheme (some-> (.getScheme uri) str/lower-case)]
    (when-not (contains? #{"rtmpq" "quic"} scheme)
      (throw (ex-info (str "Unsupported RTMP-over-QUIC URL scheme: " url) {:url url})))
    (let [host   (.getHost uri)
          port   (let [p (.getPort uri)] (if (pos? p) p 443))
          path   (.replaceAll (or (.getPath uri) "") "^/+|/+$" "")
          parts  (.split path "/" 2)
          _      (when (< (alength parts) 2)
                   (throw (ex-info (str "RTMP-over-QUIC URL must include /<app>/<stream>: " url) {:url url})))
          app    (aget parts 0)
          sname  (aget parts 1)
          query  (.getRawQuery uri)
          stream (if query (str sname "?" query) sname)
          tc-url (str "rtmp://" host (when (not= port 1935) (str ":" port)) "/" app)]
      {:host   host
       :port   port
       :app    app
       :stream stream
       :tc-url tc-url})))

(defn- read-until-command!
  [{:keys [in rstate]} pred]
  (loop [n 0]
    (when (> n 100)
      (throw (ex-info "Timed out waiting for RTMP-over-QUIC server command response" {})))
    (let [msg (chunk/read-message in rstate)]
      (when-not msg
        (throw (ex-info "RTMP-over-QUIC server closed stream unexpectedly" {})))
      (when (= (:message-type-id msg) proto/msg-set-chunk-size)
        (chunk/set-chunk-size! rstate (proto/read-u32-be (:payload msg) 0)))
      (if (or (= (:message-type-id msg) proto/msg-command-amf0)
              (= (:message-type-id msg) proto/msg-command-amf3))
        (let [cmd (proto/decode-command msg)]
          (if (pred cmd)
            cmd
            (recur (inc n))))
        (recur (inc n))))))

(defn quic-stats-snapshot
  "Read zero-RTT local QUIC transport & loss telemetry directly from the sender's QUIC stack."
  [^QuicClientConnection conn]
  (let [^Statistics st (.getStats conn)]
    {:bytes-sent      (.bytesSent st)
     :data-bytes-sent (.dataBytesSent st)
     :packets-sent    (.packetsSent st)
     :packets-lost    (.lostPackets st)
     :smoothed-rtt-ms (.smoothedRtt st)
     :latest-rtt-ms   (.latestRtt st)
     :rtt-var-ms      (.rttVar st)
     :efficiency      (.efficiency st)}))

(defn connect-publish!
  "Connect to an RTMP-over-QUIC server (e.g. rtmpq://127.0.0.1:4444/live/screen)
   and complete the QUIC TLS 1.3 + RTMP 1.0 publish handshake.
   Returns a client map drop-in compatible with srs.rtmp.client and srs.publisher.sender."
  ([^String rtmpq-url] (connect-publish! rtmpq-url {}))
  ([^String rtmpq-url {:keys [chunk-size alpn]
                       :or   {chunk-size 4096 alpn "rtmp"}}]
   (let [{:keys [host port app stream tc-url] :as info} (parse-rtmpq-url rtmpq-url)
         conn   (-> (QuicClientConnection/newBuilder)
                    (.host ^String host)
                    (.port (int port))
                    (.applicationProtocol ^String alpn)
                    (.noServerCertificateCheck)
                    (.connectTimeout (Duration/ofSeconds 5))
                    (.logger (NullLogger.))
                    (.build))
         _      (.connect conn)
         ^QuicStream qstream (.createStream conn true)
         in     (DataInputStream. (BufferedInputStream. (.getInputStream qstream) 65536))
         out    (DataOutputStream. (BufferedOutputStream. (.getOutputStream qstream) 65536))
         rstate (chunk/create-reader-state)
         wstate (chunk/create-writer-state)
         client {:protocol   :rtmp-quic
                 :quic-conn  conn
                 :quic-stream qstream
                 :in         in
                 :out        out
                 :rstate     rstate
                 :wstate     wstate
                 :url        rtmpq-url
                 :info       info}]
     (try
       ;; 1. Standard RTMP 1.0 Handshake (C0/C1/C2) inside the QUIC bidirectional stream
       (handshake/client-handshake! in out)

       ;; 2. Set outgoing chunk size
       (chunk/write-message! out wstate (proto/set-chunk-size-msg (long chunk-size)))
       (chunk/set-chunk-size! wstate (long chunk-size))

       ;; 3. connect
       (chunk/write-message! out wstate
                             (proto/command-msg
                              0
                              ["connect" 1.0
                               {"app"            app
                                "type"           "nonprivate"
                                "flashVer"       "FMLE/3.0 (compatible; srs-clj-quic)"
                                "tcUrl"          tc-url
                                "objectEncoding" 0.0}]))
       (let [conn-res (read-until-command! client #(and (= "_result" (first %)) (= 1.0 (double (second %)))))
             code     (get (nth conn-res 3 nil) "code")]
         (when (and code (not= "NetConnection.Connect.Success" code))
           (throw (ex-info (str "RTMP-over-QUIC connect failed: " code) {:response conn-res}))))

       ;; 4. releaseStream + FCPublish + createStream
       (chunk/write-message! out wstate (proto/command-msg 0 ["releaseStream" 2.0 nil stream]))
       (chunk/write-message! out wstate (proto/command-msg 0 ["FCPublish" 3.0 nil stream]))
       (chunk/write-message! out wstate (proto/command-msg 0 ["createStream" 4.0 nil]))
       (let [cs-res    (read-until-command! client #(and (= "_result" (first %)) (= 4.0 (double (second %)))))
             stream-id (long (or (nth cs-res 3 nil) 1))]

         ;; 5. publish
         (chunk/write-message! out wstate (proto/command-msg stream-id ["publish" 5.0 nil stream "live"]))
         (let [pub-res (read-until-command! client #(= "onStatus" (first %)))
               pcode   (get (nth pub-res 3 nil) "code")]
           (when (not= "NetStream.Publish.Start" pcode)
             (throw (ex-info (str "RTMP-over-QUIC publish rejected: " pcode) {:response pub-res}))))

         (assoc client
                :stream-id  stream-id
                :quic-stats #(quic-stats-snapshot conn)
                :close!     (fn []
                              (try
                                (chunk/write-message! out wstate (proto/command-msg 0 ["FCUnpublish" 6.0 nil stream]))
                                (chunk/write-message! out wstate (proto/command-msg 0 ["deleteStream" 7.0 nil (double stream-id)]))
                                (catch Exception _ nil))
                              (try (.close (.getOutputStream qstream)) (catch Exception _ nil))
                              (try (.close conn) (catch Exception _ nil)))))
       (catch Exception e
         (try (.close conn) (catch Exception _ nil))
         (throw e))))))
