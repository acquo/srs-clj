(ns srs.http.flv
  "HTTP Media Server serving both HTTP-FLV (GET /<app>/<stream>.flv)
   and HLS (GET /<app>/<stream>.m3u8, GET /<app>/<stream>-<seq>.ts)."
  (:require [srs.core.gop-cache :as gop]
            [srs.core.hub :as hub]
            [srs.flv.muxer :as muxer]
            [srs.hls.segmenter :as hls]
            [srs.http.hooks :as hooks]
            [srs.rtmp.protocol :as proto])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.io IOException OutputStream]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent Executors LinkedBlockingQueue TimeUnit]))

(set! *warn-on-reflection* true)

(defn parse-flv-path
  "Parse '/<app>/<stream>.flv' into {:app :name :stream-key} or nil if invalid."
  [^String path]
  (when (and path (.endsWith path ".flv"))
    (let [trimmed (.replaceAll path "^/+|/+$" "")
          parts   (.split trimmed "/" 2)]
      (when (= 2 (alength parts))
        (let [^String app   (aget parts 0)
              ^String raw   (aget parts 1)
              ^String sname (.substring raw 0 (- (.length raw) 4))]
          (when (and (pos? (.length app)) (pos? (.length sname)))
            (hub/normalize-stream-key app sname)))))))

(defn parse-m3u8-path
  "Parse '/<app>/<stream>.m3u8' into {:app :name :stream-key} or nil."
  [^String path]
  (when (and path (.endsWith path ".m3u8"))
    (let [trimmed (.replaceAll path "^/+|/+$" "")
          parts   (.split trimmed "/" 2)]
      (when (= 2 (alength parts))
        (let [^String app   (aget parts 0)
              ^String raw   (aget parts 1)
              ^String sname (.substring raw 0 (- (.length raw) 5))]
          (when (and (pos? (.length app)) (pos? (.length sname)))
            (hub/normalize-stream-key app sname)))))))

(defn parse-ts-path
  "Parse '/<app>/<stream>-<seq>.ts' into {:app :name :stream-key :seq} or nil."
  [^String path]
  (when (and path (.endsWith path ".ts"))
    (let [trimmed (.replaceAll path "^/+|/+$" "")
          parts   (.split trimmed "/" 2)]
      (when (= 2 (alength parts))
        (let [^String app  (aget parts 0)
              ^String raw  (aget parts 1)
              ^String base (.substring raw 0 (- (.length raw) 3))
              dash-idx     (.lastIndexOf base (int \-))]
          (when (and (pos? (.length app)) (pos? dash-idx))
            (let [sname (.substring base 0 dash-idx)
                  seq-s (.substring base (inc dash-idx))
                  seq-n (parse-long seq-s)]
              (when (and (pos? (.length sname)) (some? seq-n))
                (assoc (hub/normalize-stream-key app sname) :seq seq-n)))))))))

(defn- send-bytes!
  [^HttpExchange exchange ^long status ^String content-type ^bytes bs]
  (let [headers (.getResponseHeaders exchange)]
    (.set headers "Content-Type" content-type)
    (.set headers "Cache-Control" "no-cache")
    (.set headers "Access-Control-Allow-Origin" "*")
    (.sendResponseHeaders exchange (int status) (long (alength bs)))
    (with-open [os (.getResponseBody exchange)]
      (.write os bs))))

(defn- send-text!
  [^HttpExchange exchange ^long status ^String body]
  (send-bytes! exchange status "text/plain; charset=utf-8" (.getBytes body StandardCharsets/UTF_8)))

(defn- header-packet?
  [{:keys [message-type-id] :as pkt}]
  (or (= message-type-id proto/msg-data-amf0)
      (= message-type-id proto/msg-data-amf3)
      (gop/video-seq-header? pkt)
      (gop/audio-seq-header? pkt)))

(defn- handle-flv-stream!
  [hub ^HttpExchange exchange sinfo]
  (let [remote    (.getRemoteAddress exchange)
        ip        (.getHostAddress (.getAddress remote))
        port      (.getPort remote)
        raw-query (.getRawQuery (.getRequestURI exchange))
        param     (if raw-query (str "?" raw-query) "")
        tc-url    (str "http-flv://" ip ":" port (:stream-key sinfo) ".flv")
        client-id (hub/register-client! hub {:ip ip :port port})
        hook-ctx  {:client-id client-id
                   :ip        ip
                   :app       (:app sinfo)
                   :stream    (:name sinfo)
                   :param     param
                   :tc-url    tc-url}
        hook-res  (hooks/invoke-hook! @(:hooks hub) :on-play hook-ctx)]
    (if-not (:ok hook-res)
      (do
        (hub/unregister-client! hub client-id)
        (send-text! exchange 403 "Forbidden: rejected by on_play webhook\n"))
      (let [{:keys [stream ^LinkedBlockingQueue queue]} (hub/subscribe! hub sinfo client-id)
            gc        @(:gop-cache stream)
            has-vid?  (or (some? (:video-seq-hdr gc)) (nil? (:audio-seq-hdr gc)))
            has-aud?  (if (and (nil? (:video-seq-hdr gc)) (nil? (:audio-seq-hdr gc)))
                        true
                        (some? (:audio-seq-hdr gc)))
            headers   (.getResponseHeaders exchange)
            base-ts   (volatile! nil)
            sent-vol  (volatile! 0)]
        (hub/update-client! hub client-id {:type   "http-flv-play"
                                           :app    (:app sinfo)
                                           :stream (:name sinfo)
                                           :tc-url tc-url})
        (try
          (.set headers "Content-Type" "video/x-flv")
          (.set headers "Cache-Control" "no-cache")
          (.set headers "Access-Control-Allow-Origin" "*")
          (.sendResponseHeaders exchange 200 0)
          (with-open [^OutputStream os (.getResponseBody exchange)]
            (vswap! sent-vol + (muxer/write-flv-header! os has-vid? has-aud?))
            (hub/update-client! hub client-id {:bytes-out @sent-vol})
            (loop []
              (let [pkt (.poll queue 500 TimeUnit/MILLISECONDS)]
                (cond
                  (nil? pkt)
                  (recur)

                  (= :unpublish (:event pkt))
                  nil

                  :else
                  (let [mtype (long (:message-type-id pkt))
                        tag-type (cond
                                   (= mtype proto/msg-audio) 8
                                   (= mtype proto/msg-video) 9
                                   (or (= mtype proto/msg-data-amf0)
                                       (= mtype proto/msg-data-amf3)) 18
                                   :else nil)]
                    (when tag-type
                      (let [raw-ts (long (or (:timestamp pkt) 0))
                            out-ts (if (header-packet? pkt)
                                     0
                                     (do
                                       (when (nil? @base-ts)
                                         (vreset! base-ts raw-ts))
                                       (max 0 (- raw-ts ^long @base-ts))))
                            written (muxer/write-flv-tag! os tag-type out-ts (:payload pkt))]
                        (vswap! sent-vol + written)
                        (hub/update-client! hub client-id {:bytes-out @sent-vol})))
                    (recur))))))
          (catch IOException _ nil)
          (catch InterruptedException _ nil)
          (finally
            (hub/unsubscribe! hub (:stream-key sinfo) client-id)
            (hub/unregister-client! hub client-id)
            (hooks/invoke-hook-async! @(:hooks hub) :on-stop hook-ctx)))))))

(defn- handle-hls-m3u8!
  [hub ^HttpExchange exchange sinfo]
  (let [remote    (.getRemoteAddress exchange)
        ip        (.getHostAddress (.getAddress remote))
        raw-query (.getRawQuery (.getRequestURI exchange))
        param     (if raw-query (str "?" raw-query) "")
        hook-res  (hooks/invoke-hook! @(:hooks hub) :on-play
                                      {:client-id (str "hls-" ip)
                                       :ip        ip
                                       :app       (:app sinfo)
                                       :stream    (:name sinfo)
                                       :param     param
                                       :tc-url    (str "hls://" (:stream-key sinfo) ".m3u8")})]
    (if-not (:ok hook-res)
      (send-text! exchange 403 "Forbidden: rejected by on_play webhook\n")
      (if-let [seg-atom (hub/get-stream-hls hub (:stream-key sinfo))]
        (if-let [^String playlist (hls/render-m3u8 seg-atom)]
          (send-bytes! exchange 200 "application/vnd.apple.mpegurl; charset=utf-8"
                       (.getBytes playlist StandardCharsets/UTF_8))
          (send-text! exchange 404 "HLS playlist not ready yet (waiting for first segment)\n"))
        (send-text! exchange 404 "Stream not found\n")))))

(defn- handle-hls-ts!
  [hub ^HttpExchange exchange {:keys [stream-key seq]}]
  (if-let [seg-atom (hub/get-stream-hls hub stream-key)]
    (if-let [^bytes data (hls/get-segment-bytes seg-atom (long seq))]
      (send-bytes! exchange 200 "video/MP2T" data)
      (send-text! exchange 404 "HLS segment not found\n"))
    (send-text! exchange 404 "Stream not found\n")))

(defn start-flv-server!
  "Start the HTTP media server (HTTP-FLV + HLS) on (:http-flv-host config) / (:http-flv-port config).
   Pass :http-flv-port 0 for an ephemeral OS-assigned port."
  [hub config]
  (let [host   (or (:http-flv-host config) "0.0.0.0")
        port   (int (or (:http-flv-port config) 8080))
        server (HttpServer/create (InetSocketAddress. ^String host port) 0)]
    (.createContext
     server "/"
     (reify HttpHandler
       (handle [_ exchange]
         (let [method (.getRequestMethod exchange)
               path   (.getPath (.getRequestURI exchange))]
           (cond
             (= "OPTIONS" method)
             (let [hdrs (.getResponseHeaders exchange)]
               (.set hdrs "Access-Control-Allow-Origin" "*")
               (.set hdrs "Access-Control-Allow-Methods" "GET, OPTIONS")
               (.sendResponseHeaders exchange 204 -1)
               (.close exchange))

             (not= "GET" method)
             (send-text! exchange 405 "Method Not Allowed")

             (= "/" path)
             (send-text! exchange 200
                         "srs-clj HTTP Media Server\n  HTTP-FLV: GET /<app>/<stream>.flv\n  HLS     : GET /<app>/<stream>.m3u8\n")

             :else
             (cond
               (.endsWith path ".flv")
               (if-let [sinfo (parse-flv-path path)]
                 (handle-flv-stream! hub exchange sinfo)
                 (send-text! exchange 404 "Not Found. Expected /<app>/<stream>.flv\n"))

               (.endsWith path ".m3u8")
               (if-let [sinfo (parse-m3u8-path path)]
                 (handle-hls-m3u8! hub exchange sinfo)
                 (send-text! exchange 404 "Not Found. Expected /<app>/<stream>.m3u8\n"))

               (.endsWith path ".ts")
               (if-let [tinfo (parse-ts-path path)]
                 (handle-hls-ts! hub exchange tinfo)
                 (send-text! exchange 404 "Not Found. Expected /<app>/<stream>-<seq>.ts\n"))

               :else
               (send-text! exchange 404 "Not Found\n")))))))
    (.setExecutor server (Executors/newVirtualThreadPerTaskExecutor))
    (.start server)
    {:host  host
     :port  (.getPort (.getAddress server))
     :stop! (fn [] (.stop server 0))}))
