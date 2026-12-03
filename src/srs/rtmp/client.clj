(ns srs.rtmp.client
  "Pure Clojure RTMP 1.0 Publish Client.
   Performs RTMP handshake, connect, releaseStream, FCPublish, createStream, publish,
   and streams metadata, audio, and video packets to any RTMP server (srs-clj, SRS, OBS/nginx-rtmp)."
  (:require [clojure.string :as str]
            [srs.rtmp.chunk :as chunk]
            [srs.rtmp.handshake :as handshake]
            [srs.rtmp.protocol :as proto])
  (:import [java.io BufferedInputStream BufferedOutputStream DataInputStream DataOutputStream]
           [java.net Socket URI]))

(set! *warn-on-reflection* true)

(defn parse-rtmp-url
  "Parse 'rtmp://host[:port]/app/stream[?query]' into {:host :port :app :stream :tc-url}."
  [^String url]
  (let [uri    (URI/create url)
        scheme (.getScheme uri)]
    (when-not (= "rtmp" (some-> scheme str/lower-case))
      (throw (ex-info (str "Unsupported RTMP URL scheme: " url) {:url url})))
    (let [host   (.getHost uri)
          port   (let [p (.getPort uri)] (if (pos? p) p 1935))
          path   (.replaceAll (or (.getPath uri) "") "^/+|/+$" "")
          parts  (.split path "/" 2)
          _      (when (< (alength parts) 2)
                   (throw (ex-info (str "RTMP URL must include /<app>/<stream>: " url) {:url url})))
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
      (throw (ex-info "Timed out waiting for RTMP server command response" {})))
    (let [msg (chunk/read-message in rstate)]
      (when-not msg
        (throw (ex-info "RTMP server closed connection unexpectedly" {})))
      (when (= (:message-type-id msg) proto/msg-set-chunk-size)
        (chunk/set-chunk-size! rstate (proto/read-u32-be (:payload msg) 0)))
      (if (or (= (:message-type-id msg) proto/msg-command-amf0)
              (= (:message-type-id msg) proto/msg-command-amf3))
        (let [cmd (proto/decode-command msg)]
          (if (pred cmd)
            cmd
            (recur (inc n))))
        (recur (inc n))))))

(defn connect-publish!
  "Connect to an RTMP server and complete the publish handshake.
   Returns a publisher client map {:socket :in :out :rstate :wstate :stream-id :url :info :close!}."
  ([^String rtmp-url] (connect-publish! rtmp-url {:chunk-size 4096}))
  ([^String rtmp-url {:keys [chunk-size] :or {chunk-size 4096}}]
   (let [{:keys [host port app stream tc-url] :as info} (parse-rtmp-url rtmp-url)
         sock   (Socket. ^String host (int port))
         _      (do (.setTcpNoDelay sock true)
                    (.setSoTimeout sock 10000))
         in     (DataInputStream. (BufferedInputStream. (.getInputStream sock) 65536))
         out    (DataOutputStream. (BufferedOutputStream. (.getOutputStream sock) 65536))
         rstate (chunk/create-reader-state)
         wstate (chunk/create-writer-state)
         client {:socket sock :in in :out out :rstate rstate :wstate wstate :url rtmp-url :info info}]
     (try
       ;; 1. Handshake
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
                                "flashVer"       "FMLE/3.0 (compatible; srs-clj)"
                                "tcUrl"          tc-url
                                "objectEncoding" 0.0}]))
       (let [conn-res (read-until-command! client #(and (= "_result" (first %)) (= 1.0 (double (second %)))))
             code     (get (nth conn-res 3 nil) "code")]
         (when (and code (not= "NetConnection.Connect.Success" code))
           (throw (ex-info (str "RTMP connect failed: " code) {:response conn-res}))))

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
             (throw (ex-info (str "RTMP publish rejected: " pcode) {:response pub-res}))))

         ;; Clear read timeout for long-running publish session
         (.setSoTimeout sock 0)
         (assoc client
                :stream-id stream-id
                :close!    (fn []
                             (try
                               (chunk/write-message! out wstate (proto/command-msg 0 ["FCUnpublish" 6.0 nil stream]))
                               (chunk/write-message! out wstate (proto/command-msg 0 ["deleteStream" 7.0 nil (double stream-id)]))
                               (catch Exception _ nil))
                             (try (.close sock) (catch Exception _ nil)))))
       (catch Exception e
         (try (.close sock) (catch Exception _ nil))
         (throw e))))))

(defn send-metadata!
  "Send @setDataFrame / onMetaData message to the RTMP server."
  [{:keys [out wstate stream-id]} props-map]
  (chunk/write-message! out wstate
                        (proto/data-msg stream-id 0 ["@setDataFrame" "onMetaData" props-map])))

(defn send-video!
  "Send an RTMP video packet (type 9) with FLV video tag payload."
  [{:keys [out wstate stream-id]} ^long ts-ms ^bytes payload]
  (chunk/write-message! out wstate
                        {:csid              proto/csid-video
                         :timestamp         ts-ms
                         :message-type-id   proto/msg-video
                         :message-stream-id stream-id
                         :payload           payload}))

(defn send-audio!
  "Send an RTMP audio packet (type 8) with FLV audio tag payload."
  [{:keys [out wstate stream-id]} ^long ts-ms ^bytes payload]
  (chunk/write-message! out wstate
                        {:csid              proto/csid-audio
                         :timestamp         ts-ms
                         :message-type-id   proto/msg-audio
                         :message-stream-id stream-id
                         :payload           payload}))

(defn send-tag!
  "Send an FLV tag map {:message-type-id :timestamp :payload} directly over RTMP."
  [{:keys [out wstate stream-id]} {:keys [message-type-id timestamp ^bytes payload]}]
  (let [mtype (long message-type-id)
        csid  (case mtype
                8  proto/csid-audio
                9  proto/csid-video
                18 proto/csid-data
                proto/csid-command)]
    (chunk/write-message! out wstate
                          {:csid              csid
                           :timestamp         (long (or timestamp 0))
                           :message-type-id   mtype
                           :message-stream-id stream-id
                           :payload           payload})))
