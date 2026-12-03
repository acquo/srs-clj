(ns srs.core.hub
  "Live Stream Hub (analogous to SRS SrsLiveSource).
   Manages active streams, publishers, players, GOP cache, and client/stream telemetry."
  (:require [srs.core.gop-cache :as gop]
            [srs.core.transcoder :as tx]
            [srs.hls.segmenter :as hls])
  (:import [java.util.concurrent LinkedBlockingQueue]
           [java.util.concurrent.atomic AtomicLong]))

(set! *warn-on-reflection* true)

(defn create-hub
  [config]
  {:config     config
   :hooks      (atom (or (:hooks config) {}))
   :transcoder (tx/create-manager config)
   :rtmp-port  (atom (:rtmp-port config))
   :started-at (System/currentTimeMillis)
   :client-seq (AtomicLong. 0)
   :clients    (atom {})
   :streams    (atom {})})

(defn normalize-stream-key
  "Build canonical stream key '/<app>/<name>' stripping query params from stream name."
  [app stream-name]
  (let [clean-app  (.replaceAll (str (or app "live")) "^/+|/+$" "")
        ^String raw-name (first (.split (str (or stream-name "")) "\\?" 2))
        clean-name (.replaceAll raw-name "^/+|/+$" "")]
    {:stream-key (str "/" clean-app "/" clean-name)
     :app        clean-app
     :name       clean-name}))

(defn register-client!
  "Register a new TCP client connection and return its unique client-id."
  [hub {:keys [ip port]}]
  (let [cid (str "c-" (.incrementAndGet ^AtomicLong (:client-seq hub)))]
    (swap! (:clients hub) assoc cid
           {:id         cid
            :ip         ip
            :port       port
            :type       "connecting"
            :app        nil
            :stream     nil
            :tc-url     nil
            :started-at (System/currentTimeMillis)
            :bytes-in   0
            :bytes-out  0})
    cid))

(defn update-client!
  [hub client-id kvs]
  (swap! (:clients hub)
         (fn [m]
           (if (contains? m client-id)
             (update m client-id merge kvs)
             m))))

(defn unregister-client!
  [hub client-id]
  (swap! (:clients hub) dissoc client-id))

(defn- get-or-create-stream!
  [hub {:keys [stream-key app name]}]
  (let [streams-atom (:streams hub)]
    (or (get @streams-atom stream-key)
        (let [new-stream {:id        stream-key
                          :app       app
                          :name      name
                          :publisher (atom nil)
                          :players   (atom {})
                          :gop-cache (atom (gop/create-cache (:config hub)))
                          :hls       (hls/create-segmenter name (:config hub))
                          :stats     (atom {:frames-in 0 :bytes-in 0 :bytes-out 0})}]
          (get (swap! streams-atom
                      (fn [m]
                        (if (contains? m stream-key)
                          m
                          (assoc m stream-key new-stream))))
               stream-key)))))

(defn- maybe-cleanup-stream!
  [hub stream-key]
  (when-let [s (get @(:streams hub) stream-key)]
    (when (and (nil? @(:publisher s))
               (empty? @(:players s)))
      (swap! (:streams hub)
             (fn [m]
               (if-let [cur (get m stream-key)]
                 (if (and (nil? @(:publisher cur))
                          (empty? @(:players cur)))
                   (dissoc m stream-key)
                   m)
                 m))))))

(defn publish-start!
  "Claim publisher ownership of a stream. Returns {:ok true :stream stream}
   or {:ok false :reason :already-publishing}."
  [hub stream-info client-id]
  (let [stream   (get-or-create-stream! hub stream-info)
        pub-atom (:publisher stream)
        claimed? (compare-and-set! pub-atom nil {:client-id  client-id
                                                 :started-at (System/currentTimeMillis)})]
    (if claimed?
      (do
        (swap! (:gop-cache stream) gop/clear-cache)
        (hls/clear! (:hls stream))
        (update-client! hub client-id {:type   "fmle-publish"
                                       :app    (:app stream-info)
                                       :stream (:name stream-info)})
        (tx/on-publish-start! (:transcoder hub) @(:rtmp-port hub) (:stream-key stream-info))
        {:ok true :stream stream})
      {:ok false :reason :already-publishing})))

(defn publish-stop!
  "Release publisher ownership of a stream and notify connected players."
  [hub stream-key client-id]
  (when-let [stream (get @(:streams hub) stream-key)]
    (let [cur @(:publisher stream)]
      (when (= (:client-id cur) client-id)
        (reset! (:publisher stream) nil)
        (swap! (:gop-cache stream) gop/clear-cache)
        (hls/clear! (:hls stream))
        (tx/on-publish-stop! (:transcoder hub) stream-key)
        ;; Notify players of unpublish event
        (doseq [[_ {:keys [^LinkedBlockingQueue queue]}] @(:players stream)]
          (.offer queue {:event :unpublish}))
        (maybe-cleanup-stream! hub stream-key)))))

(defn- drop-oldest-gop-from-queue!
  "Whole-GOP drop for a full player LinkedBlockingQueue (prevents visual artifacts on slow players).
   Preserves sequence headers/metadata, drops the oldest GOP up to the next keyframe,
   and returns true if the player must skip P-frames until the next keyframe."
  [^LinkedBlockingQueue queue]
  (let [items (java.util.ArrayList.)]
    (.drainTo queue items)
    (let [v          (vec items)
          kf-indices (vec (keep-indexed (fn [i pkt] (when (gop/video-keyframe? pkt) i)) v))]
      (if (>= (count kf-indices) 2)
        (let [start-i (long (nth kf-indices 0))
              end-i   (long (nth kf-indices 1))]
          (doseq [[i pkt] (map-indexed vector v)]
            (when (or (< i start-i) (>= i end-i)
                      (gop/video-seq-header? pkt)
                      (gop/audio-seq-header? pkt))
              (.offer queue pkt)))
          false)
        (do
          (doseq [pkt v]
            (when (or (gop/video-seq-header? pkt) (gop/audio-seq-header? pkt))
              (.offer queue pkt)))
          true)))))

(defn broadcast!
  "Update GOP cache, feed HLS segmenter, and enqueue a media/metadata packet to all subscribed players.
   Uses Whole-GOP dropping on full player queues so slow players never receive corrupted P-frames."
  [hub stream-key {:keys [^bytes payload] :as packet}]
  (when-let [stream (get @(:streams hub) stream-key)]
    (let [plen (if payload (alength payload) 0)
          kf?  (gop/video-keyframe? packet)
          vid? (= 9 (:message-type-id packet))
          seq? (or (gop/video-seq-header? packet) (gop/audio-seq-header? packet))]
      (locking stream
        (swap! (:gop-cache stream) gop/update-cache packet)
        (doseq [[_ {:keys [^LinkedBlockingQueue queue awaiting-kf?]}] @(:players stream)]
          (cond
            seq?
            (.offer queue packet)

            (and @awaiting-kf? vid? (not kf?))
            nil ;; Skip orphaned P-frames until next clean keyframe

            :else
            (do
              (when (and @awaiting-kf? kf?)
                (reset! awaiting-kf? false))
              (when-not (.offer queue packet)
                (let [wait-kf? (drop-oldest-gop-from-queue! queue)]
                  (reset! awaiting-kf? wait-kf?)
                  (when (or (not wait-kf?) kf? (not vid?))
                    (.offer queue packet))))))))
      (hls/ingest-packet! (:hls stream) packet)
      (swap! (:stats stream)
             (fn [st]
               (-> st
                   (update :frames-in inc)
                   (update :bytes-in + plen)))))))

(defn get-stream-hls
  "Return the HLS segmenter atom for stream-key, or nil if stream does not exist."
  [hub stream-key]
  (when-let [s (get @(:streams hub) stream-key)]
    (:hls s)))

(defn subscribe!
  "Subscribe a player to a stream. Returns {:stream stream :queue LinkedBlockingQueue}.
   Atomically snapshots GOP cache replay and registers the player so no frame is lost in between."
  [hub stream-info client-id]
  (let [stream (get-or-create-stream! hub stream-info)
        qsize  (int (get-in hub [:config :player-queue-size] 512))
        queue  (LinkedBlockingQueue. qsize)]
    (locking stream
      (let [replay (gop/replay-packets @(:gop-cache stream))]
        (doseq [pkt replay]
          (.offer queue pkt))
        (swap! (:players stream) assoc client-id {:client-id    client-id
                                                  :queue        queue
                                                  :awaiting-kf? (atom false)
                                                  :started-at   (System/currentTimeMillis)})))
    (update-client! hub client-id {:type   "rtmp-play"
                                   :app    (:app stream-info)
                                   :stream (:name stream-info)})
    {:stream stream :queue queue}))

(defn unsubscribe!
  "Unsubscribe a player from a stream."
  [hub stream-key client-id]
  (when-let [stream (get @(:streams hub) stream-key)]
    (swap! (:players stream) dissoc client-id)
    (maybe-cleanup-stream! hub stream-key)))

(defn snapshot-streams
  "Return SRS-style stream list for HTTP API."
  [hub]
  (mapv (fn [[_ s]]
          (let [pub   @(:publisher s)
                stats @(:stats s)
                pl    @(:players s)
                gc    @(:gop-cache s)]
            {:id          (:id s)
             :name        (:name s)
             :app         (:app s)
             :url         (:id s)
             :video_codec (when-let [vc (:video-codec gc)] (name vc))
             :clients     (+ (if pub 1 0) (count pl))
             :publish     {:active (boolean pub)
                           :cid    (:client-id pub)}
             :frames_in   (:frames-in stats)
             :recv_bytes  (:bytes-in stats)}))
        @(:streams hub)))

(defn snapshot-clients
  "Return SRS-style client list for HTTP API."
  [hub]
  (mapv (fn [[_ c]]
          {:id        (:id c)
           :ip        (:ip c)
           :port      (:port c)
           :type      (:type c)
           :app       (:app c)
           :stream    (:stream c)
           :tcUrl     (:tc-url c)
           :alive_ms  (- (System/currentTimeMillis) ^long (:started-at c))
           :recv_bytes (:bytes-in c)
           :send_bytes (:bytes-out c)})
        @(:clients hub)))

(defn snapshot-summary
  "Return server summary for HTTP API."
  [hub]
  {:version   (get-in hub [:config :version])
   :uptime_ms (- (System/currentTimeMillis) ^long (:started-at hub))
   :streams   (count @(:streams hub))
   :clients   (count @(:clients hub))})
