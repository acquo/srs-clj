(ns srs.http.hooks
  "SRS-compatible HTTP WebHooks (on_publish, on_unpublish, on_play, on_stop).
   POSTs JSON payloads to configured callback URLs and gates publish/play on {\"code\": 0}."
  (:require [clojure.data.json :as json]
            [clojure.string :as str])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]))

(set! *warn-on-reflection* true)

(def ^:private action-names
  {:on-publish   "on_publish"
   :on-unpublish "on_unpublish"
   :on-play      "on_play"
   :on-stop      "on_stop"})

(def ^:private ^HttpClient shared-client
  (-> (HttpClient/newBuilder)
      (.connectTimeout (Duration/ofMillis 3000))
      (.build)))

(defn extract-param
  "Extract '?query' portion from a raw stream name (e.g. 'live1?token=abc' -> '?token=abc')."
  [raw-stream-name]
  (let [s (str (or raw-stream-name ""))
        idx (.indexOf s (int \?))]
    (if (neg? idx) "" (.substring s idx))))

(defn- response-allowed?
  [^long status ^String body]
  (when (= 200 status)
    (let [trimmed (str/trim (or body ""))]
      (or (= "0" trimmed)
          (try
            (let [parsed (json/read-str trimmed :key-fn keyword)]
              (= 0 (:code parsed)))
            (catch Exception _ false))))))

(defn invoke-hook!
  "Synchronously invoke an SRS-compatible HTTP WebHook.
   Returns {:ok true} if no hook URL is configured or callback returns HTTP 200 + {\"code\": 0}.
   Returns {:ok false :reason ...} if rejected or callback fails."
  [hooks-cfg event-key {:keys [client-id ip app stream param tc-url]}]
  (let [url (get hooks-cfg event-key)]
    (if (str/blank? url)
      {:ok true :skipped true}
      (let [timeout-ms (long (or (:timeout-ms hooks-cfg) 3000))
            payload    (json/write-str
                        {:action    (get action-names event-key (name event-key))
                         :client_id client-id
                         :ip        ip
                         :app       app
                         :stream    stream
                         :param     (or param "")
                         :tcUrl     (or tc-url "")})]
        (try
          (let [req  (-> (HttpRequest/newBuilder (URI/create url))
                         (.timeout (Duration/ofMillis timeout-ms))
                         (.header "Content-Type" "application/json; charset=utf-8")
                         (.POST (HttpRequest$BodyPublishers/ofString payload))
                         (.build))
                resp (.send shared-client req (HttpResponse$BodyHandlers/ofString))
                code (.statusCode resp)
                body (.body resp)]
            (if (response-allowed? code body)
              {:ok true :status code}
              {:ok false :reason :hook-rejected :status code :body body}))
          (catch Exception e
            {:ok false :reason :hook-error :error (.getMessage e)}))))))

(defn invoke-hook-async!
  "Fire-and-forget WebHook invocation on a Virtual Thread (for on_unpublish / on_stop)."
  [hooks-cfg event-key ctx]
  (when-not (str/blank? (get hooks-cfg event-key))
    (Thread/startVirtualThread
     (fn []
       (invoke-hook! hooks-cfg event-key ctx)))))
