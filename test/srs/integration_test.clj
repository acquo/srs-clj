(ns srs.integration-test
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [nrepl.core :as nrepl]
            [srs.config :as config]
            [srs.main :as main]
            [srs.rtmp.amf0 :as amf0]
            [srs.rtmp.chunk :as chunk]
            [srs.rtmp.handshake :as handshake]
            [srs.rtmp.protocol :as proto])
  (:import [java.io BufferedInputStream BufferedOutputStream DataInputStream DataOutputStream InputStream]
           [java.net Socket URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.util Arrays]))

(defn- connect-rtmp-client
  [port]
  (let [sock   (Socket. "127.0.0.1" (int port))
        _      (.setSoTimeout sock 5000)
        in     (DataInputStream. (BufferedInputStream. (.getInputStream sock)))
        out    (DataOutputStream. (BufferedOutputStream. (.getOutputStream sock)))
        rstate (chunk/create-reader-state)
        wstate (chunk/create-writer-state)]
    (handshake/client-handshake! in out)
    {:socket sock :in in :out out :rstate rstate :wstate wstate}))

(defn- read-until-command
  [{:keys [in rstate]} pred]
  (loop [n 0]
    (when (> n 50)
      (throw (ex-info "Timed out waiting for RTMP command" {})))
    (let [msg (chunk/read-message in rstate)]
      (when (= (:message-type-id msg) proto/msg-set-chunk-size)
        (chunk/set-chunk-size! rstate (proto/read-u32-be (:payload msg) 0)))
      (if (and (= (:message-type-id msg) proto/msg-command-amf0)
               (pred (proto/decode-command msg)))
        (proto/decode-command msg)
        (recur (inc n))))))

(defn- http-get-json
  [port path]
  (let [client (HttpClient/newHttpClient)
        req    (-> (HttpRequest/newBuilder (URI/create (str "http://127.0.0.1:" port path)))
                   (.GET)
                   (.build))
        resp   (.send client req (HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode resp)
     :body   (json/read-str (.body resp) :key-fn keyword)}))

(defn- read-flv-tag
  [^DataInputStream dis]
  (let [tag-type (.readUnsignedByte dis)
        d0 (.readUnsignedByte dis)
        d1 (.readUnsignedByte dis)
        d2 (.readUnsignedByte dis)
        data-size (bit-or (bit-shift-left d0 16) (bit-shift-left d1 8) d2)
        t0 (.readUnsignedByte dis)
        t1 (.readUnsignedByte dis)
        t2 (.readUnsignedByte dis)
        te (.readUnsignedByte dis)
        ts (bit-or (bit-shift-left te 24) (bit-shift-left t0 16) (bit-shift-left t1 8) t2)
        _sid (byte-array 3)
        _ (.readFully dis _sid)
        payload (byte-array data-size)
        _ (.readFully dis payload)
        prev-size (.readInt dis)]
    {:tag-type tag-type :timestamp ts :payload payload :prev-size prev-size}))

(deftest end-to-end-rtmp-http-flv-and-nrepl-test
  (testing "Real TCP RTMP publish + RTMP play + HTTP-FLV play + HTTP API + nREPL inspection"
    (let [cfg (assoc config/default-config
                     :rtmp-host "127.0.0.1"
                     :rtmp-port 0
                     :http-api-host "127.0.0.1"
                     :http-api-port 0
                     :http-flv-host "127.0.0.1"
                     :http-flv-port 0
                     :srt-port 0
                     :rtc-port 0
                     :moq-port 0
                     :nrepl-enabled? true
                     :nrepl-host "127.0.0.1"
                     :nrepl-port 0
                     :write-nrepl-port-file? false)
          sys        (main/start-system! cfg)
          rtmp-port  (get-in sys [:rtmp :port])
          http-port  (get-in sys [:api :port])
          flv-port   (get-in sys [:flv :port])
          nrepl-port (get-in sys [:nrepl :port])]
      (try
        (let [pub (connect-rtmp-client rtmp-port)]
          (try
            ;; 1. Publisher connect -> createStream -> publish
            (chunk/write-message! (:out pub) (:wstate pub)
                                  (proto/command-msg 0 ["connect" 1.0 {"app" "live" "tcUrl" (str "rtmp://127.0.0.1:" rtmp-port "/live")}]))
            (let [conn-res (read-until-command pub #(= "_result" (first %)))]
              (is (= "NetConnection.Connect.Success" (get (nth conn-res 3) "code"))))

            (chunk/write-message! (:out pub) (:wstate pub)
                                  (proto/command-msg 0 ["createStream" 2.0 nil]))
            (let [cs-res (read-until-command pub #(= "_result" (first %)))]
              (is (= 1.0 (nth cs-res 3))))

            (chunk/write-message! (:out pub) (:wstate pub)
                                  (proto/command-msg 1 ["publish" 0.0 nil "teststream" "live"]))
            (let [pub-res (read-until-command pub #(= "onStatus" (first %)))]
              (is (= "NetStream.Publish.Start" (get (nth pub-res 3) "code"))))

            ;; 2. Publisher sends metadata, AVC seq hdr, AAC seq hdr, and a keyframe at ts=5000
            (let [meta-payload (amf0/encode-all ["@setDataFrame" "onMetaData" {"width" 1280.0 "height" 720.0}])
                  avc-seq      (byte-array (map unchecked-byte [0x17 0x00 0x00 0x00 0x00 0x01 0x42]))
                  aac-seq      (byte-array (map unchecked-byte [0xAF 0x00 0x11 0x90]))
                  keyframe     (byte-array (map unchecked-byte [0x17 0x01 0x00 0x00 0x00 0xDE 0xAD 0xBE 0xEF]))]
              (chunk/write-message! (:out pub) (:wstate pub)
                                    {:csid 5 :timestamp 0 :message-type-id proto/msg-data-amf0 :message-stream-id 1 :payload meta-payload})
              (chunk/write-message! (:out pub) (:wstate pub)
                                    {:csid 6 :timestamp 0 :message-type-id proto/msg-video :message-stream-id 1 :payload avc-seq})
              (chunk/write-message! (:out pub) (:wstate pub)
                                    {:csid 4 :timestamp 0 :message-type-id proto/msg-audio :message-stream-id 1 :payload aac-seq})
              (chunk/write-message! (:out pub) (:wstate pub)
                                    {:csid 6 :timestamp 5000 :message-type-id proto/msg-video :message-stream-id 1 :payload keyframe})

              (Thread/sleep 100)

              ;; 3. Check HTTP API reports the active stream
              (let [{:keys [status body]} (http-get-json http-port "/api/v1/streams")]
                (is (= 200 status))
                (is (= 0 (:code body)))
                (is (= "/live/teststream" (:url (first (:streams body))))))

              ;; 4. Verify HTTP-FLV playback receives FLV header + 4 replayed tags (with timestamp rebased to 0)
              (let [http-client (HttpClient/newHttpClient)
                    req         (-> (HttpRequest/newBuilder (URI/create (str "http://127.0.0.1:" flv-port "/live/teststream.flv")))
                                    (.GET)
                                    (.build))
                    resp        (.send http-client req (HttpResponse$BodyHandlers/ofInputStream))]
                (is (= 200 (.statusCode resp)))
                (is (= "video/x-flv" (.orElse (.firstValue (.headers resp) "content-type") nil)))
                (with-open [^InputStream in-stream (.body resp)]
                  (let [dis (DataInputStream. in-stream)
                        hdr (byte-array 13)]
                    (.readFully dis hdr)
                    (is (= [(byte \F) (byte \L) (byte \V) (byte 1) (byte 5)] (vec (take 5 hdr))))
                    (let [t1 (read-flv-tag dis)
                          t2 (read-flv-tag dis)
                          t3 (read-flv-tag dis)
                          t4 (read-flv-tag dis)]
                      (is (= 18 (:tag-type t1)))
                      (is (= "onMetaData" (first (amf0/decode-all (:payload t1)))))
                      (is (= 9 (:tag-type t2)))
                      (is (Arrays/equals avc-seq ^bytes (:payload t2)))
                      (is (= 8 (:tag-type t3)))
                      (is (Arrays/equals aac-seq ^bytes (:payload t3)))
                      (is (= 9 (:tag-type t4)))
                      ;; Timestamp rebased from 5000 -> 0 for clean HTTP-FLV startup
                      (is (= 0 (:timestamp t4)))
                      (is (Arrays/equals keyframe ^bytes (:payload t4))))

                    ;; 5. While HTTP-FLV player is still connected, inspect via real nREPL connection!
                    (with-open [conn (nrepl/connect :host "127.0.0.1" :port nrepl-port)]
                      (let [c       (nrepl/client conn 3000)
                            eval-fn (fn [code]
                                      (first (nrepl/response-values (nrepl/message c {:op "eval" :code code}))))
                            st      (eval-fn "(srs.repl/status)")
                            gop     (eval-fn "(srs.repl/gop-info \"/live/teststream\")")
                            cl      (eval-fn "(srs.repl/clients)")]
                        (is (= rtmp-port (get-in st [:ports :rtmp])))
                        (is (= flv-port (get-in st [:ports :http-flv])))
                        (is (= 1 (:streams st)))
                        (is (true? (:has-metadata? gop)))
                        (is (true? (:has-video-seq-hdr? gop)))
                        (is (true? (:has-audio-seq-hdr? gop)))
                        (is (= 1 (:cached-frames gop)))
                        (is (some #(= "http-flv-play" (:type %)) cl)))))))

              ;; 6. Also verify RTMP player still receives GOP replay cleanly
              (let [player (connect-rtmp-client rtmp-port)]
                (try
                  (chunk/write-message! (:out player) (:wstate player)
                                        (proto/command-msg 0 ["connect" 1.0 {"app" "live"}]))
                  (read-until-command player #(= "_result" (first %)))
                  (chunk/write-message! (:out player) (:wstate player)
                                        (proto/command-msg 0 ["createStream" 2.0 nil]))
                  (read-until-command player #(= "_result" (first %)))
                  (chunk/write-message! (:out player) (:wstate player)
                                        (proto/command-msg 1 ["play" 0.0 nil "teststream"]))
                  (let [play-res (read-until-command player #(and (= "onStatus" (first %))
                                                                  (= "NetStream.Play.Start" (get (nth % 3) "code"))))]
                    (is (= "NetStream.Play.Start" (get (nth play-res 3) "code"))))
                  (let [m1 (chunk/read-message (:in player) (:rstate player))
                        m2 (chunk/read-message (:in player) (:rstate player))
                        m3 (chunk/read-message (:in player) (:rstate player))
                        m4 (chunk/read-message (:in player) (:rstate player))]
                    (is (= proto/msg-data-amf0 (:message-type-id m1)))
                    (is (Arrays/equals avc-seq ^bytes (:payload m2)))
                    (is (Arrays/equals aac-seq ^bytes (:payload m3)))
                    (is (Arrays/equals keyframe ^bytes (:payload m4))))
                  (finally
                    (.close ^Socket (:socket player))))))
            (finally
              (.close ^Socket (:socket pub)))))
        (finally
          ((:stop! sys)))))))
