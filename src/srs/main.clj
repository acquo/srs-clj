(ns srs.main
  "Main entry point for srs-clj (Simple Realtime Server in Clojure)."
  (:require [srs.config :as config]
            [srs.core.hub :as hub]
            [srs.core.transcoder :as tx]
            [srs.http.api :as http-api]
            [srs.http.flv :as http-flv]
            [srs.moq.server :as moq-server]
            [srs.repl :as srs-repl]
            [srs.rtc.server :as rtc-server]
            [srs.rtmp.quic-server :as rtmp-quic-server]
            [srs.rtmp.server :as rtmp-server]
            [srs.srt.server :as srt-server])
  (:gen-class))

(defn start-system!
  "Start the complete srs-clj system (Hub + RTMP + HTTP-FLV/HLS + HTTP API/Web Console + optional nREPL)."
  [cfg]
  (let [h          (hub/create-hub cfg)
        ports-atom (atom {})
        rtmp       (rtmp-server/start-server! h cfg)
        _          (reset! (:rtmp-port h) (:port rtmp))
        flv        (http-flv/start-flv-server! h cfg)
        srt        (srt-server/start-srt-server! h cfg)
        rtc        (rtc-server/start-rtc-server! h cfg)
        moq        (moq-server/start-moq-server! h cfg)
        rtmp-quic  (when (and (:rtmp-quic-port cfg) (>= (long (:rtmp-quic-port cfg)) 0))
                     (rtmp-quic-server/start-server! h cfg (:rtmp-quic-port cfg)))
        nrepl      (when (:nrepl-enabled? cfg)
                     (srs-repl/start-nrepl! cfg))
        _          (reset! ports-atom {:rtmp      (:port rtmp)
                                       :rtmp-quic (:port rtmp-quic)
                                       :http-flv  (:port flv)
                                       :srt       (:port srt)
                                       :rtc       (:port rtc)
                                       :moq       (:port moq)
                                       :nrepl     (:port nrepl)})
        api        (http-api/start-api! h cfg ports-atom rtc)
        sys        {:config    cfg
                    :hub       h
                    :rtmp      rtmp
                    :rtmp-quic rtmp-quic
                    :flv       flv
                    :srt       srt
                    :rtc       rtc
                    :moq       moq
                    :api       api
                    :nrepl     nrepl
                    :stop!     (fn []
                                 (tx/stop-all! (:transcoder h))
                                 (when nrepl ((:stop! nrepl)))
                                 (when rtmp-quic ((:stop! rtmp-quic)))
                                 (when moq ((:stop! moq)))
                              (when rtc ((:stop! rtc)))
                              (when srt ((:stop! srt)))
                              ((:stop! flv))
                              ((:stop! rtmp))
                              ((:stop! api)))}]
    (srs-repl/set-system! sys)
    sys))

(defn -main
  [& args]
  (let [cfg (-> (config/parse-args args)
                (assoc :write-nrepl-port-file? true))
        sys (start-system! cfg)]
    (println (str "srs-clj " (:version cfg) " started"))
    (println (str "  Web Console : http://127.0.0.1:" (:port (:api sys)) "/"))
    (println (str "  RTMP listen : rtmp://" (:rtmp-host cfg) ":" (:port (:rtmp sys)) "/live/<stream>"))
    (when-let [s (:srt sys)]
      (println (str "  SRT listen  : srt://127.0.0.1:" (:port s) "?streamid=#!::r=live/<stream>,m=publish")))
    (when-let [r (:rtc sys)]
      (println (str "  WebRTC UDP  : udp://" (:candidate-ip r) ":" (:port r) " (WHEP: POST /rtc/v1/whep/?app=live&stream=<stream>)")))
    (when-let [m (:moq sys)]
      (println (str "  MoQ QUIC    : moq://127.0.0.1:" (:port m) "/live/<stream> (ALPN moq-00, 1 QUIC stream/GOP)")))
    (when-let [rq (:rtmp-quic sys)]
      (println (str "  RTMP-QUIC   : rtmpq://127.0.0.1:" (:port rq) "/live/<stream> (ALPN rtmp, Tencent-style QUIC ingest)")))
    (println (str "  HTTP-FLV    : http://" (:http-flv-host cfg) ":" (:port (:flv sys)) "/live/<stream>.flv"))
    (println (str "  HLS         : http://" (:http-flv-host cfg) ":" (:port (:flv sys)) "/live/<stream>.m3u8"))
    (println (str "  HTTP API    : http://" (:http-api-host cfg) ":" (:port (:api sys)) "/api/v1/streams"))
    (when-let [nr (:nrepl sys)]
      (println (str "  nREPL       : nrepl://" (:host nr) ":" (:port nr) " (use srs.repl/status, streams, clients, gop-info)")))
    (.addShutdownHook
     (Runtime/getRuntime)
     (Thread. ^Runnable (fn []
                          (println "Shutting down srs-clj...")
                          ((:stop! sys)))))
    ;; Block main thread until interrupted
    @(promise)))
