(ns srs.http.hooks-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [srs.http.hooks :as hooks])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]))

(defn- start-mock-webhook-server!
  [received-atom handler-fn]
  (let [srv (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]
    (.createContext
     srv "/hook"
     (reify HttpHandler
       (handle [_ ex]
         (let [body-str (String. (.readAllBytes (.getRequestBody ex)) StandardCharsets/UTF_8)
               parsed   (json/read-str body-str :key-fn keyword)
               _        (swap! received-atom conj parsed)
               {:keys [status body]} (handler-fn parsed)
               resp-bs  (.getBytes (json/write-str body) StandardCharsets/UTF_8)]
           (.set (.getResponseHeaders ex) "Content-Type" "application/json")
           (.sendResponseHeaders ex (int status) (long (alength resp-bs)))
           (with-open [os (.getResponseBody ex)]
             (.write os resp-bs))))))
    (.start srv)
    {:port  (.getPort (.getAddress srv))
     :url   (str "http://127.0.0.1:" (.getPort (.getAddress srv)) "/hook")
     :stop! (fn [] (.stop srv 0))}))

(deftest webhook-allow-and-reject-test
  (testing "on_publish allows when token matches and rejects when token is invalid"
    (let [received (atom [])
          mock     (start-mock-webhook-server!
                    received
                    (fn [{:keys [param]}]
                      (if (= param "?token=secret")
                        {:status 200 :body {:code 0}}
                        {:status 200 :body {:code 403 :msg "bad token"}})))]
      (try
        (let [cfg {:on-publish (:url mock) :timeout-ms 2000}
              ok-res  (hooks/invoke-hook! cfg :on-publish
                                          {:client-id "c-1" :ip "127.0.0.1" :app "live"
                                           :stream "s1" :param "?token=secret" :tc-url "rtmp://127.0.0.1/live"})
              bad-res (hooks/invoke-hook! cfg :on-publish
                                          {:client-id "c-2" :ip "127.0.0.1" :app "live"
                                           :stream "s1" :param "?token=wrong" :tc-url "rtmp://127.0.0.1/live"})]
          (is (true? (:ok ok-res)))
          (is (false? (:ok bad-res)))
          (is (= :hook-rejected (:reason bad-res)))
          (is (= 2 (count @received)))
          (is (= "on_publish" (:action (first @received)))))
        (finally
          ((:stop! mock)))))))

(deftest extract-param-test
  (is (= "?token=abc&user=1" (hooks/extract-param "livestream?token=abc&user=1")))
  (is (= "" (hooks/extract-param "livestream"))))
