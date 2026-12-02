(ns srs.http.api
  "SRS-compatible lightweight HTTP Status API powered by JDK's built-in HttpServer."
  (:require [clojure.data.json :as json]
            [srs.core.hub :as hub])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent Executors]))

(set! *warn-on-reflection* true)

(defn- send-json!
  [^HttpExchange exchange ^long status body-map]
  (let [payload (.getBytes (json/write-str body-map) StandardCharsets/UTF_8)
        headers (.getResponseHeaders exchange)]
    (.set headers "Content-Type" "application/json; charset=utf-8")
    (.set headers "Access-Control-Allow-Origin" "*")
    (.sendResponseHeaders exchange (int status) (long (alength payload)))
    (with-open [os (.getResponseBody exchange)]
      (.write os payload))))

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

(defn start-api!
  "Start the HTTP API server on (:http-api-host config) / (:http-api-port config).
   Pass :http-api-port 0 for an ephemeral port.
   Returns handle map with :port and :stop!."
  [hub config]
  (let [host   (or (:http-api-host config) "0.0.0.0")
        port   (int (or (:http-api-port config) 1985))
        server (HttpServer/create (InetSocketAddress. ^String host port) 0)]
    (.createContext server "/api/v1/versions"
                    (make-handler
                     (fn [_]
                       {:code 0
                        :data {:version (get config :version "0.1.0-clj")
                               :engine  "srs-clj"}})))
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
    (.setExecutor server (Executors/newVirtualThreadPerTaskExecutor))
    (.start server)
    {:host  host
     :port  (.getPort (.getAddress server))
     :stop! (fn [] (.stop server 0))}))
