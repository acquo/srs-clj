(ns srs.core.transcoder
  "SRS-style FFmpeg transcoding supervisor.
   Pulls from local RTMP source stream, transcodes with configured preset, and republishes
   to local RTMP under '<stream>_<profile>' with automatic loop prevention and cleanup."
  (:require [clojure.string :as str])
  (:import [java.io BufferedReader InputStreamReader]
           [java.util.concurrent TimeUnit]
           [java.util.concurrent.atomic AtomicLong]))

(set! *warn-on-reflection* true)

(def default-presets
  "Built-in transcoding presets (video codec, resolution, bitrate, audio)."
  {"h264" {:name "h264" :label "H.264 (Copy size)" :vcodec "libx264" :vbitrate "2500k" :scale nil      :acodec "aac" :abitrate "96k"}
   "720p" {:name "720p" :label "720p H.264"        :vcodec "libx264" :vbitrate "2000k" :scale "1280:720" :acodec "aac" :abitrate "96k"}
   "480p" {:name "480p" :label "480p H.264"        :vcodec "libx264" :vbitrate "1000k" :scale "854:480"  :acodec "aac" :abitrate "64k"}
   "360p" {:name "360p" :label "360p H.264"        :vcodec "libx264" :vbitrate "600k"  :scale "640:360"  :acodec "aac" :abitrate "48k"}
   "hevc" {:name "hevc" :label "HEVC / H.265"      :vcodec "libx265" :vbitrate "1500k" :scale nil        :acodec "aac" :abitrate "64k"}})

(defn create-manager
  [config]
  {:ffmpeg-bin    (or (:ffmpeg-bin config) "ffmpeg")
   :auto-profiles (atom (vec (or (:transcode-profiles config) [])))
   :presets       (atom default-presets)
   :seq           (AtomicLong. 0)
   :jobs          (atom {})
   :output-keys   (atom #{})})

(defn build-ffmpeg-cmd
  "Build the FFmpeg command vector to transcode input-url -> output-url using preset."
  [ffmpeg-bin input-url output-url {:keys [vcodec vbitrate scale acodec abitrate]}]
  (let [base [ffmpeg-bin
              "-hide_banner"
              "-loglevel" "warning"
              "-i" input-url
              "-c:v" (or vcodec "libx264")
              "-preset" "ultrafast"
              "-tune" "zerolatency"
              "-pix_fmt" "yuv420p"]
        with-x265 (if (= vcodec "libx265")
                    (into base ["-x265-params" "keyint=30:min-keyint=30:bframes=0:log-level=error"])
                    (into base ["-g" "30"]))
        with-scale (if scale
                     (into with-x265 ["-vf" (str "scale=" scale)])
                     with-x265)
        with-vb    (if vbitrate
                     (into with-scale ["-b:v" vbitrate])
                     with-scale)
        with-audio (into with-vb ["-c:a" (or acodec "aac")
                                  "-b:a" (or abitrate "64k")
                                  "-f" "flv"
                                  output-url])]
    with-audio))

(defn output-stream-key?
  "True if stream-key is currently a transcoder output (prevents infinite transcoding loops)."
  [mgr stream-key]
  (contains? @(:output-keys mgr) stream-key))

(defn- parse-stream-key
  [^String stream-key]
  (let [trimmed (.replaceAll (str (or stream-key "")) "^/+|/+$" "")
        parts   (.split trimmed "/" 2)]
    (when (= 2 (alength parts))
      {:app (aget parts 0) :name (aget parts 1) :stream-key (str "/" (aget parts 0) "/" (aget parts 1))})))

(defn start-job!
  "Start an FFmpeg transcoding job pulling from local RTMP `source-key` (e.g. \"/live/hevc\")
   and publishing to `<source-key>_<profile>`."
  [mgr rtmp-port source-key profile-name]
  (let [pname  (name profile-name)
        preset (get @(:presets mgr) pname)
        parsed (parse-stream-key source-key)]
    (cond
      (nil? parsed)
      {:ok false :reason :invalid-source}

      (nil? preset)
      {:ok false :reason :unknown-profile :available (vec (keys @(:presets mgr)))}

      (output-stream-key? mgr (:stream-key parsed))
      {:ok false :reason :source-is-transcode-output}

      :else
      (let [out-name   (str (:name parsed) "_" pname)
            out-key    (str "/" (:app parsed) "/" out-name)
            dup?       (some #(and (= (:source-key %) (:stream-key parsed))
                                   (= (:profile %) pname)
                                   (= (:status %) :running))
                             (vals @(:jobs mgr)))]
        (if dup?
          {:ok false :reason :already-running :target-key out-key}
          (let [job-id    (str "tx-" (.incrementAndGet ^AtomicLong (:seq mgr)))
                in-url    (str "rtmp://127.0.0.1:" rtmp-port (:stream-key parsed))
                out-url   (str "rtmp://127.0.0.1:" rtmp-port out-key)
                cmd       (build-ffmpeg-cmd (:ffmpeg-bin mgr) in-url out-url preset)
                pb        (doto (ProcessBuilder. ^java.util.List cmd)
                            (.redirectErrorStream true))
                proc      (.start pb)
                job-entry {:id         job-id
                           :source-key (:stream-key parsed)
                           :target-key out-key
                           :profile    pname
                           :vcodec     (:vcodec preset)
                           :scale      (:scale preset)
                           :vbitrate   (:vbitrate preset)
                           :status     :running
                           :started-at (System/currentTimeMillis)
                           :process    proc
                           :last-log   nil}]
            (swap! (:output-keys mgr) conj out-key)
            (swap! (:jobs mgr) assoc job-id job-entry)
            ;; Monitor process output & exit on a lightweight Virtual Thread
            (Thread/startVirtualThread
             (fn []
               (try
                 (with-open [rdr (BufferedReader. (InputStreamReader. (.getInputStream proc)))]
                   (loop []
                     (when-let [line (.readLine rdr)]
                       (when-not (str/blank? line)
                         (swap! (:jobs mgr) assoc-in [job-id :last-log] line))
                       (recur))))
                 (catch Exception _ nil)
                 (finally
                   (let [code (try (.waitFor proc) (catch Exception _ -1))]
                     (swap! (:output-keys mgr) disj out-key)
                     (swap! (:jobs mgr)
                            (fn [m]
                              (if (contains? m job-id)
                                (update m job-id assoc :status :stopped :exit-code code :process nil)
                                m))))))))
            {:ok true :id job-id :source-key (:stream-key parsed) :target-key out-key :profile pname}))))))

(defn stop-job!
  "Stop a running transcoding job by id."
  [mgr job-id]
  (if-let [{:keys [^Process process target-key]} (get @(:jobs mgr) job-id)]
    (do
      (when process
        (.destroy process)
        (when-not (.waitFor process 2 TimeUnit/SECONDS)
          (.destroyForcibly process)))
      (swap! (:output-keys mgr) disj target-key)
      (swap! (:jobs mgr) dissoc job-id)
      {:ok true :id job-id})
    {:ok false :reason :not-found}))

(defn on-publish-start!
  "Trigger any configured auto-transcode profiles when a non-transcoded stream starts publishing."
  [mgr rtmp-port stream-key]
  (when (and mgr (not (output-stream-key? mgr stream-key)))
    (let [profiles @(:auto-profiles mgr)]
      (when (seq profiles)
        (Thread/startVirtualThread
         (fn []
           ;; Brief delay so publisher sends sequence headers & first keyframe first
           (Thread/sleep 400)
           (doseq [p profiles]
             (start-job! mgr rtmp-port stream-key p))))))))

(defn on-publish-stop!
  "Stop all active transcoding jobs sourcing from `stream-key` when its publisher disconnects."
  [mgr stream-key]
  (when mgr
    (let [matching (for [[id job] @(:jobs mgr)
                         :when (= (:source-key job) stream-key)]
                     id)]
      (doseq [id matching]
        (stop-job! mgr id)))))

(defn stop-all!
  "Terminate all active transcoding jobs (on server shutdown)."
  [mgr]
  (when mgr
    (doseq [id (keys @(:jobs mgr))]
      (stop-job! mgr id))))

(defn snapshot-jobs
  "Return JSON/EDN-serializable list of active transcoding jobs."
  [mgr]
  (if-not mgr
    []
    (mapv (fn [[_ j]]
            {:id         (:id j)
             :source_key (:source-key j)
             :target_key (:target-key j)
             :profile    (:profile j)
             :vcodec     (:vcodec j)
             :scale      (:scale j)
             :vbitrate   (:vbitrate j)
             :status     (name (:status j))
             :alive_ms   (- (System/currentTimeMillis) ^long (:started-at j))
             :last_log   (:last-log j)})
          @(:jobs mgr))))

(defn snapshot-presets
  [mgr]
  (if-not mgr
    []
    (mapv (fn [[_ p]] p) @(:presets mgr))))
