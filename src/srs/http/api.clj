(ns srs.http.api
  "SRS-compatible lightweight HTTP Status API + ClojureScript Web Console static server."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [srs.core.hub :as hub]
            [srs.core.transcoder :as tx]
            [srs.rtc.server :as rtc-server])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent Executors]))

(set! *warn-on-reflection* true)

(defn- send-bytes!
  [^HttpExchange exchange ^long status ^String content-type ^bytes payload]
  (let [headers (.getResponseHeaders exchange)]
    (.set headers "Content-Type" content-type)
    (.set headers "Access-Control-Allow-Origin" "*")
    (.sendResponseHeaders exchange (int status) (long (alength payload)))
    (with-open [os (.getResponseBody exchange)]
      (.write os payload))))

(defn- send-json!
  [^HttpExchange exchange ^long status body-map]
  (send-bytes! exchange status "application/json; charset=utf-8"
               (.getBytes (json/write-str body-map) StandardCharsets/UTF_8)))

(defn- make-handler
  [f]
  (reify HttpHandler
    (handle [_ exchange]
      (try
        (if (= "GET" (.getRequestMethod exchange))
          (send-json! exchange 200 (f exchange))
          (send-json! exchange 405 {:code 405 :error "Method Not Allowed"}))
        (catch Exception e
          (send-json! exchange 500 {:code 500 :error (.getMessage e)}))))))

(defn- content-type-for
  ^String [^String path]
  (cond
    (.endsWith path ".html") "text/html; charset=utf-8"
    (.endsWith path ".js")   "application/javascript; charset=utf-8"
    (.endsWith path ".css")  "text/css; charset=utf-8"
    (.endsWith path ".json") "application/json; charset=utf-8"
    (.endsWith path ".svg")  "image/svg+xml"
    (.endsWith path ".png")  "image/png"
    :else                    "application/octet-stream"))

(defn- static-handler
  []
  (reify HttpHandler
    (handle [_ exchange]
      (try
        (if (not= "GET" (.getRequestMethod exchange))
          (send-json! exchange 405 {:code 405 :error "Method Not Allowed"})
          (let [raw-path (.getPath (.getRequestURI exchange))
                rel-path (if (or (= "/" raw-path) (= "" raw-path))
                           "index.html"
                           (.replaceFirst raw-path "^/+" ""))]
            (if (or (str/includes? rel-path "..") (str/includes? rel-path "\\"))
              (send-json! exchange 403 {:code 403 :error "Forbidden"})
              (if-let [res (io/resource (str "public/" rel-path))]
                (with-open [is (.openStream res)]
                  (let [bs (.readAllBytes is)]
                    (send-bytes! exchange 200 (content-type-for rel-path) bs)))
                (send-json! exchange 404 {:code 404 :error "Not Found"})))))
        (catch Exception e
          (send-json! exchange 500 {:code 500 :error (.getMessage e)}))))))

(defn- parse-query-params
  [^String q]
  (into {}
        (when (and q (not (str/blank? q)))
          (for [kv (str/split q #"&")
                :let [[k v] (str/split kv #"=" 2)]
                :when (and k v)]
            [k (java.net.URLDecoder/decode ^String v "UTF-8")]))))

(defn- make-rtc-handler
  "Handle standard WHEP/WHIP (application/sdp) and SRS JSON (/rtc/v1/play/, /rtc/v1/publish/)."
  [rtc-srv mode srs-json?]
  (reify HttpHandler
    (handle [_ exchange]
      (try
        (let [method (.getRequestMethod exchange)]
          (case method
            "OPTIONS"
            (let [hdrs (.getResponseHeaders exchange)]
              (.set hdrs "Access-Control-Allow-Origin" "*")
              (.set hdrs "Access-Control-Allow-Methods" "POST, OPTIONS, DELETE")
              (.set hdrs "Access-Control-Allow-Headers" "Content-Type, Authorization")
              (.sendResponseHeaders exchange 204 -1)
              (.close exchange))

            "POST"
            (if-not rtc-srv
              (send-json! exchange 503 {:code 503 :error "WebRTC server disabled"})
              (let [body-str (String. (.readAllBytes (.getRequestBody exchange)) StandardCharsets/UTF_8)
                    q        (parse-query-params (.getRawQuery (.getRequestURI exchange)))]
                (if srs-json?
                  (let [req    (json/read-str body-str :key-fn keyword)
                        surl   (or (:streamurl req) "webrtc://127.0.0.1/live/livestream")
                        parts  (str/split (str/replace surl #"^webrtc://[^/]+/" "") #"/" 2)
                        app    (or (first parts) "live")
                        stream (or (second parts) "livestream")
                        {:keys [answer-sdp session-id]}
                        (rtc-server/create-session! rtc-srv {:mode mode :app app :stream stream :offer-sdp (:sdp req)})]
                    (send-json! exchange 200 {:code 0 :server "srs-clj" :sdp answer-sdp :sessionid session-id}))
                  (let [app    (or (get q "app") "live")
                        stream (or (get q "stream") "livestream")
                        {:keys [answer-sdp session-id]}
                        (rtc-server/create-session! rtc-srv {:mode mode :app app :stream stream :offer-sdp body-str})
                        hdrs   (.getResponseHeaders exchange)
                        bytes  (.getBytes ^String answer-sdp StandardCharsets/UTF_8)]
                    (.set hdrs "Content-Type" "application/sdp")
                    (.set hdrs "Access-Control-Allow-Origin" "*")
                    (.set hdrs "Location" (str "/rtc/v1/session/" session-id))
                    (.sendResponseHeaders exchange 201 (long (alength bytes)))
                    (with-open [os (.getResponseBody exchange)]
                      (.write os bytes))))))

            (send-json! exchange 405 {:code 405 :error "Method Not Allowed"})))
        (catch Exception e
          (send-json! exchange 500 {:code 500 :error (.getMessage e)}))))))

(defn start-api!
  "Start the HTTP API + Web Console server on (:http-api-host config) / (:http-api-port config).
   Pass :http-api-port 0 for an ephemeral port.
   Optional ports-atom supplies actual bound ports for /api/v1/config."
  ([hub config] (start-api! hub config (atom {}) nil))
  ([hub config ports-atom] (start-api! hub config ports-atom nil))
  ([hub config ports-atom rtc-srv]
   (let [host   (or (:http-api-host config) "0.0.0.0")
         port   (int (or (:http-api-port config) 1985))
         server (HttpServer/create (InetSocketAddress. ^String host port) 0)
         actual-port (.getPort (.getAddress server))]
     (.createContext server "/api/v1/versions"
                     (make-handler
                      (fn [_]
                        {:code 0
                         :data {:version (get config :version "0.5.0-clj")
                                :engine  "srs-clj"}})))
     (.createContext server "/api/v1/config"
                     (make-handler
                      (fn [_]
                        (let [p @ports-atom]
                          {:code 0
                           :data {:version       (get config :version "0.5.0-clj")
                                  :rtmp_port     (or (:rtmp p) (:rtmp-port config))
                                  :http_flv_port (or (:http-flv p) (:http-flv-port config))
                                  :srt_port      (or (:srt p) (:srt-port config))
                                  :rtc_port      (or (:rtc p) (:rtc-port config))
                                  :http_api_port actual-port
                                  :nrepl_port    (:nrepl p)}}))))
     (.createContext server "/api/v1/summaries"
                     (make-handler
                      (fn [_]
                        {:code 0
                         :data (hub/snapshot-summary hub)})))
     (.createContext server "/api/v1/streams"
                     (make-handler
                      (fn [_]
                        {:code    0
                         :streams (hub/snapshot-streams hub)})))
     (.createContext server "/api/v1/clients"
                     (make-handler
                      (fn [_]
                        {:code    0
                         :clients (hub/snapshot-clients hub)})))
     (.createContext server "/api/v1/transcoders"
                     (reify HttpHandler
                       (handle [_ exchange]
                         (try
                           (let [method (.getRequestMethod exchange)
                                 path   (.getPath (.getRequestURI exchange))
                                 mgr    (:transcoder hub)]
                             (case method
                               "OPTIONS"
                               (let [hdrs (.getResponseHeaders exchange)]
                                 (.set hdrs "Access-Control-Allow-Origin" "*")
                                 (.set hdrs "Access-Control-Allow-Methods" "GET, POST, DELETE, OPTIONS")
                                 (.set hdrs "Access-Control-Allow-Headers" "Content-Type")
                                 (.sendResponseHeaders exchange 204 -1)
                                 (.close exchange))

                               "GET"
                               (send-json! exchange 200
                                           {:code    0
                                            :jobs    (tx/snapshot-jobs mgr)
                                            :presets (tx/snapshot-presets mgr)})

                               "POST"
                               (let [body-str (String. (.readAllBytes (.getRequestBody exchange)) StandardCharsets/UTF_8)
                                     req      (json/read-str body-str :key-fn keyword)
                                     res      (tx/start-job! mgr @(:rtmp-port hub) (:source req) (:profile req))]
                                 (if (:ok res)
                                   (send-json! exchange 200 {:code 0 :job res})
                                   (send-json! exchange 400 {:code 400 :error (name (:reason res)) :detail res})))

                               "DELETE"
                               (let [prefix "/api/v1/transcoders/"
                                     job-id (when (.startsWith path prefix)
                                              (.substring path (.length prefix)))
                                     res    (if (seq job-id)
                                              (tx/stop-job! mgr job-id)
                                              {:ok false :reason :missing-id})]
                                 (if (:ok res)
                                   (send-json! exchange 200 {:code 0 :stopped job-id})
                                   (send-json! exchange 404 {:code 404 :error (name (:reason res))})))

                               (send-json! exchange 405 {:code 405 :error "Method Not Allowed"})))
                           (catch Exception e
                             (send-json! exchange 500 {:code 500 :error (.getMessage e)}))))))
     (.createContext server "/rtc/v1/whep/" (make-rtc-handler rtc-srv :play false))
     (.createContext server "/rtc/v1/whip/" (make-rtc-handler rtc-srv :publish false))
     (.createContext server "/rtc/v1/play/" (make-rtc-handler rtc-srv :play true))
     (.createContext server "/rtc/v1/publish/" (make-rtc-handler rtc-srv :publish true))
     (.createContext server "/" (static-handler))
     (.setExecutor server (Executors/newVirtualThreadPerTaskExecutor))
     (.start server)
     {:host  host
      :port  actual-port
      :stop! (fn [] (.stop server 0))})))
