(ns srs.repl
  "Embedded nREPL server and live inspection helpers for srs-clj.
   Connect with any nREPL client (CIDER, Calva, Conjure, nrepl.core) and run:
     (srs.repl/status)
     (srs.repl/streams)
     (srs.repl/clients)
     (srs.repl/gop-info \"/live/livestream\")"
  (:require [clojure.java.io :as io]
            [nrepl.server :as nrepl-server]
            [srs.core.hub :as hub]
            [srs.core.transcoder :as tx]
            [srs.hls.segmenter :as hls]))

(defonce current-system (atom nil))

(defn set-system!
  [sys]
  (reset! current-system sys))

(defn- require-sys!
  []
  (or @current-system
      (throw (ex-info "No srs-clj system is currently registered in srs.repl/current-system" {}))))

(defn status
  "Return live server summary including all listening ports."
  []
  (let [sys (require-sys!)
        h   (:hub sys)]
    (assoc (hub/snapshot-summary h)
           :ports {:rtmp     (get-in sys [:rtmp :port])
                   :http-api (get-in sys [:api :port])
                   :http-flv (get-in sys [:flv :port])
                   :nrepl    (get-in sys [:nrepl :port])})))

(defn streams
  "Return active live streams snapshot."
  []
  (hub/snapshot-streams (:hub (require-sys!))))

(defn clients
  "Return all connected clients (RTMP publishers, RTMP players, HTTP-FLV players)."
  []
  (hub/snapshot-clients (:hub (require-sys!))))

(defn gop-info
  "Inspect the live GOP cache state for a stream key (e.g. \"/live/livestream\")."
  [stream-key]
  (let [h (:hub (require-sys!))]
    (if-let [s (get @(:streams h) stream-key)]
      (let [c @(:gop-cache s)]
        {:stream-key         stream-key
         :enabled?           (:enabled? c)
         :video-codec        (:video-codec c)
         :has-metadata?      (some? (:metadata c))
         :has-video-seq-hdr? (some? (:video-seq-hdr c))
         :has-audio-seq-hdr? (some? (:audio-seq-hdr c))
         :cached-frames      (count (:frames c))
         :players            (count @(:players s))
         :publisher          @(:publisher s)})
      {:stream-key stream-key :found? false})))

(defn hls-info
  "Inspect the live HLS segmenter state for a stream key (e.g. \"/live/livestream\")."
  [stream-key]
  (let [h (:hub (require-sys!))]
    (if-let [seg-atom (hub/get-stream-hls h stream-key)]
      (assoc (hls/hls-summary seg-atom) :stream-key stream-key)
      {:stream-key stream-key :found? false})))

(defn hooks
  "Return the currently active WebHook configuration."
  []
  @(:hooks (:hub (require-sys!))))

(defn set-hooks!
  "Dynamically update WebHook URLs at runtime (e.g. {:on-publish \"http://...\"})."
  [new-hooks]
  (swap! (:hooks (:hub (require-sys!))) merge new-hooks))

(defn transcoders
  "List active FFmpeg transcoding jobs."
  []
  (tx/snapshot-jobs (:transcoder (:hub (require-sys!)))))

(defn start-transcode!
  "Start an on-demand transcoding job (e.g. (srs.repl/start-transcode! \"/live/hevc\" :h264))."
  [source-key profile]
  (let [h (:hub (require-sys!))]
    (tx/start-job! (:transcoder h) @(:rtmp-port h) source-key profile)))

(defn stop-transcode!
  "Stop a running transcoding job by id (e.g. \"tx-1\")."
  [job-id]
  (tx/stop-job! (:transcoder (:hub (require-sys!))) job-id))

(defn set-auto-transcode!
  "Set automatic transcoding profiles for new streams (e.g. [\"480p\"] or [])."
  [profiles]
  (reset! (:auto-profiles (:transcoder (:hub (require-sys!)))) (mapv name profiles)))

(defn drop-publisher!
  "Forcibly stop the active publisher on a stream key (live ops helper)."
  [stream-key]
  (let [h (:hub (require-sys!))]
    (if-let [s (get @(:streams h) stream-key)]
      (if-let [pub @(:publisher s)]
        (do
          (hub/publish-stop! h stream-key (:client-id pub))
          {:dropped true :stream-key stream-key :client-id (:client-id pub)})
        {:dropped false :reason :no-active-publisher})
      {:dropped false :reason :stream-not-found})))

(defn start-nrepl!
  "Start an embedded nREPL server. Pass :nrepl-port 0 for an ephemeral port.
   Returns {:host :port :server :stop!}."
  [{:keys [nrepl-host nrepl-port write-nrepl-port-file?]
    :or   {nrepl-host "127.0.0.1" nrepl-port 7888 write-nrepl-port-file? false}}]
  (let [srv  (nrepl-server/start-server :bind nrepl-host :port (int nrepl-port))
        port (:port srv)
        port-file (io/file ".nrepl-port")]
    (when write-nrepl-port-file?
      (spit port-file (str port)))
    {:host   nrepl-host
     :port   port
     :server srv
     :stop!  (fn []
               (nrepl-server/stop-server srv)
               (when (and write-nrepl-port-file? (.exists port-file))
                 (.delete port-file)))}))
