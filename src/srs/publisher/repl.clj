(ns srs.publisher.repl
  "Live nREPL control plane for the running Clojure RTMP publisher.
   Connect via any nREPL client (e.g. port 17889) while streaming to:
     - (srs.publisher.repl/status)                 Inspect live ABR/DBR & Whole-GOP queue telemetry
     - (srs.publisher.repl/abr)                    Inspect full raw DBR controller state map
     - (srs.publisher.repl/history)                View recent ABR transitions & Whole-GOP drops
     - (srs.publisher.repl/set-strategy! :aimd)    Hot-swap ABR strategy (:hybrid :aimd :logarithmic :ladder :off)
     - (srs.publisher.repl/tune! {...})            Hot-tune ABR parameters live
     - (srs.publisher.repl/set-bitrate! 900000)    Manually override live H.264 encoder bitrate
     - (srs.publisher.repl/force-keyframe!)        Force immediate IDR keyframe via ICodecAPI"
  (:require [nrepl.server :as nrepl-srv]
            [srs.publisher.dbr :as dbr]
            [srs.publisher.mf-encoder :as enc]
            [srs.publisher.mf-hw-encoder :as hw-enc]
            [srs.publisher.nvenc :as nvenc]
            [srs.publisher.sender :as sender]
            [srs.publisher.throttle-proxy :as proxy]))

(set! *warn-on-reflection* true)

(defonce live-session (atom nil))

(def valid-strategies #{:hybrid :aimd :logarithmic :ladder :off})

(defn start-nrepl!
  "Start embedded nREPL server for the live publisher. Returns server map or nil if port <= 0."
  [port]
  (when (and port (pos? (long port)))
    (let [srv (nrepl-srv/start-server :bind "127.0.0.1" :port (int port))]
      (println (format "[nREPL] Publisher live control plane listening on nrepl://127.0.0.1:%d" (:port srv)))
      srv)))

(defn stop-nrepl! [srv]
  (when srv
    (nrepl-srv/stop-server srv)))

(defn attach!
  "Attach the active publisher session so nREPL clients can inspect and hot-control ABR live."
  [{:keys [dbr-atom async-tx encoder config throttle-proxy]}]
  (reset! live-session {:dbr-atom       dbr-atom
                        :async-tx       async-tx
                        :encoder        encoder
                        :config         config
                        :throttle-proxy throttle-proxy
                        :history        (atom [])
                        :started-ms     (System/currentTimeMillis)}))

(defn detach! []
  (reset! live-session nil))

(defn record-event!
  "Append an ABR or Whole-GOP event to the rolling live history (max 100 entries)."
  [event]
  (when-let [{:keys [history started-ms]} @live-session]
    (let [t-s (/ (- (System/currentTimeMillis) (long started-ms)) 1000.0)]
      (swap! history (fn [h]
                       (let [v (conj h (assoc event :t-sec (Double/parseDouble (format "%.2f" t-s))))]
                         (if (> (count v) 100) (subvec v (- (count v) 100)) v)))))))

(defn abr
  "Return the full raw ABR/DBR controller state map of the running publisher."
  []
  (if-let [{:keys [dbr-atom]} @live-session]
    @dbr-atom
    {:error :no-active-publisher}))

(defn history
  "Return recent ABR/DBR and Whole-GOP events."
  ([] (history 20))
  ([n]
   (if-let [{:keys [history]} @live-session]
     (let [h @history]
       (if (> (count h) (long n))
         (subvec h (- (count h) (long n)))
         h))
     [])))

(defn status
  "Return a clean live snapshot of ABR strategy, target bitrate, actual tx-kbps, queue depth, and drops."
  []
  (if-let [{:keys [dbr-atom async-tx config throttle-proxy started-ms]} @live-session]
    (let [d   @dbr-atom
          tel (when async-tx (sender/telemetry async-tx))]
      {:uptime-sec     (Double/parseDouble (format "%.1f" (/ (- (System/currentTimeMillis) (long started-ms)) 1000.0)))
       :url            (:url config)
       :strategy       (:strategy d)
       :throttle-kbps  (when throttle-proxy (quot (long @(:bps-atom throttle-proxy)) 1000))
       :target-kbps    (quot (long (:current-bitrate d)) 1000)
       :min-kbps       (quot (long (:min-bitrate d)) 1000)
       :max-kbps       (quot (long (:max-bitrate d)) 1000)
       :descents       (:descend-count d)
       :ascends        (:ascend-count d)
       :ascend-stage   (:ascend-stage d)
       :tx-kbps        (:tx-kbps tel)
       :queue-frames   (:queue-frames tel)
       :queue-age-ms   (:queue-age-ms tel)
       :sent-frames    (:sent-frames tel)
       :dropped-gops   (:dropped-gops tel)
       :dropped-frames (:dropped-frames tel)
       :srt-rtt-ms     (:srt-rtt-ms tel)
       :srt-naks       (:srt-naks tel)
       :congested?     (:congested? tel)
       :recent-events  (history 5)})
    {:error :no-active-publisher}))

(defn set-strategy!
  "Hot-swap the running publisher's ABR strategy (:hybrid | :aimd | :logarithmic | :ladder | :off)."
  [new-strategy]
  (let [k (keyword new-strategy)]
    (when-not (valid-strategies k)
      (throw (ex-info "Invalid ABR strategy" {:strategy k :valid valid-strategies})))
    (if-let [{:keys [dbr-atom]} @live-session]
      (let [old (:strategy @dbr-atom)]
        (swap! dbr-atom assoc :strategy k :healthy-since-ms nil :ascend-stage 0)
        (record-event! {:type :nrepl-strategy :from old :to k})
        {:ok true :prev-strategy old :strategy k})
      {:ok false :error :no-active-publisher})))

(defn tune!
  "Hot-tune ABR parameters live (e.g. {:descend-keep-ratio 0.5 :ascend-interval-ms 3000 :min-bitrate 500000})."
  [params]
  (if-let [{:keys [dbr-atom]} @live-session]
    (let [allowed (select-keys params [:min-bitrate :max-bitrate :descend-keep-ratio
                                       :min-descend-step :descend-cooldown-ms
                                       :ascend-interval-ms :congestion-send-ms])
          updated (swap! dbr-atom
                         (fn [st]
                           (let [st2 (merge st allowed)]
                             (if (or (:min-bitrate allowed) (:max-bitrate allowed))
                               (assoc st2 :ladder (dbr/build-ladder (:min-bitrate st2) (:max-bitrate st2) 6))
                               st2))))]
      (record-event! {:type :nrepl-tune :params allowed})
      {:ok true :updated allowed :abr (select-keys updated [:strategy :current-bitrate :min-bitrate :max-bitrate :ladder])})
    {:ok false :error :no-active-publisher}))

(defn set-bitrate!
  "Immediately override the live H.264 encoder bitrate (bps) via ICodecAPI and sync DBR state."
  [bps]
  (if-let [{:keys [dbr-atom encoder]} @live-session]
    (let [b   (long bps)
          old (long (:current-bitrate @dbr-atom))
          ok? (cond
                (nil? encoder)                true
                (= :nvenc (:backend encoder)) (nvenc/set-bitrate! encoder b)
                (:dxgi-mgr encoder)           (hw-enc/set-bitrate! encoder b)
                :else                         (enc/set-bitrate! encoder b))]
      (swap! dbr-atom assoc :current-bitrate b :last-change-ms (System/currentTimeMillis))
      (record-event! {:type :nrepl-bitrate :from (quot old 1000) :to (quot b 1000) :applied ok?})
      {:ok ok? :prev-kbps (quot old 1000) :target-kbps (quot b 1000)})
    {:ok false :error :no-active-publisher}))

(defn force-keyframe!
  "Immediately trigger an IDR keyframe on the live H.264 encoder via ICodecAPI or NVENC."
  []
  (if-let [{:keys [encoder]} @live-session]
    (let [ok? (cond
                (nil? encoder)                true
                (= :nvenc (:backend encoder)) (nvenc/force-keyframe! encoder)
                (:dxgi-mgr encoder)           (hw-enc/force-keyframe! encoder)
                :else                         (enc/force-keyframe! encoder))]
      (record-event! {:type :nrepl-force-idr :applied ok?})
      {:ok ok?})
    {:ok false :error :no-active-publisher}))

(defn throttle!
  "Live weak-network simulator: dynamically change TCP uplink cap (in bps) on the built-in throttle proxy.
   Example: (throttle! 500000) for 500 kbps weak network, (throttle! 20000) for blackout, (throttle! 10000000) to recover."
  [bps]
  (if-let [{:keys [throttle-proxy]} @live-session]
    (if throttle-proxy
      (let [old (long @(:bps-atom throttle-proxy))
            b   (max 8000 (long bps))]
        ((:set-bps! throttle-proxy) b)
        (record-event! {:type :nrepl-throttle :from-kbps (quot old 1000) :to-kbps (quot b 1000)})
        (println (format "[THROTTLE] Live TCP uplink cap changed: %d kbps -> %d kbps" (quot old 1000) (quot b 1000)))
        {:ok true :prev-kbps (quot old 1000) :throttle-kbps (quot b 1000)})
      {:ok false :error :throttle-proxy-not-enabled :hint "Start publisher with --throttle-kbps 10000"})
    {:ok false :error :no-active-publisher}))
