(ns srs.publisher.dbr
  "Dynamic Bitrate (DBR) congestion control for live RTMP publishing.
   Implements the two classic asymmetric algorithms:
     1. Logarithmic Descend — fast exponential/log-space backoff on congestion
     2. Ladder Ascend       — conservative step-by-step recovery up a discrete bitrate ladder.")

(defn build-ladder
  "Build an ascending vector of `rungs` bitrate levels (bps) from min-bps to max-bps."
  [min-bps max-bps rungs]
  (let [mn (long min-bps)
        mx (long max-bps)
        n  (max 2 (long rungs))]
    (if (>= mn mx)
      [mx]
      (let [step (/ (double (- mx mn)) (double (dec n)))]
        (vec (distinct
              (for [i (range n)]
                (if (= i (dec n))
                  mx
                  ;; Round to nearest 50 kbps for clean encoder targets
                  (let [raw (+ mn (* i step))]
                    (max mn (min mx (* 50000 (Math/round (/ raw 50000.0))))))))))))))

(defn create-controller
  "Create a pure functional DBR controller state map.
   Options:
     :min-bitrate         Minimum bitrate in bps (default 400000)
     :max-bitrate         Maximum/target bitrate in bps (default 2500000)
     :initial-bitrate     Starting bitrate in bps (default max-bitrate)
     :ladder              Optional explicit ascending vector of bps rungs
     :ladder-rungs        Number of rungs when auto-building ladder (default 6)
     :descend-keep-ratio  Fraction of headroom above min-bitrate kept per descent (default 0.6 => 40% drop)
     :min-descend-step    Snap to min-bitrate when headroom drops below this (default 100000 bps)
     :descend-cooldown-ms Minimum ms between consecutive descents (default 2000)
     :ascend-interval-ms  Consecutive healthy ms required before ascending one ladder rung (default 5000)
     :congestion-send-ms  Per-frame send latency threshold (ms) considered congested (default 120)"
  [{:keys [strategy min-bitrate max-bitrate initial-bitrate ladder ladder-rungs
           descend-keep-ratio min-descend-step descend-cooldown-ms
           ascend-interval-ms congestion-send-ms]
    :or   {strategy            :hybrid
           min-bitrate         400000
           max-bitrate         2500000
           ladder-rungs        6
           descend-keep-ratio  0.6
           min-descend-step    100000
           descend-cooldown-ms 2000
           ascend-interval-ms  5000
           congestion-send-ms  120}}]
  (let [mn    (long min-bitrate)
        mx    (max mn (long max-bitrate))
        init  (max mn (min mx (long (or initial-bitrate mx))))
        rungs (if (seq ladder)
                (vec (sort (distinct (map long ladder))))
                (build-ladder mn mx ladder-rungs))]
    {:strategy            (keyword strategy)
     :min-bitrate         mn
     :max-bitrate         mx
     :current-bitrate     init
     :ladder              rungs
     :descend-keep-ratio  (double descend-keep-ratio)
     :min-descend-step    (long min-descend-step)
     :descend-cooldown-ms (long descend-cooldown-ms)
     :ascend-interval-ms  (long ascend-interval-ms)
     :congestion-send-ms  (long congestion-send-ms)
     :last-change-ms      nil
     :healthy-since-ms    nil
     :ascend-stage        0
     :descend-count       0
     :ascend-count        0}))

(defn logarithmic-descend-target
  "Compute the next lower bitrate using Logarithmic Descend:
   keeps `descend-keep-ratio` of the headroom above `min-bitrate` (exponential decay =
   constant step in log(bitrate - min-bitrate)), snapping to `min-bitrate` when close."
  [{:keys [current-bitrate min-bitrate descend-keep-ratio min-descend-step]}]
  (let [cur      (long current-bitrate)
        mn       (long min-bitrate)
        headroom (- cur mn)]
    (if (<= headroom 0)
      mn
      (let [next-headroom (Math/floor (* (double headroom) (double descend-keep-ratio)))
            drop-amount   (- headroom (long next-headroom))]
        (if (or (<= next-headroom (long min-descend-step))
                (< drop-amount (long min-descend-step)))
          (max mn (- cur (long min-descend-step)))
          (+ mn (long next-headroom)))))))

(defn ladder-ascend-target
  "Find the next discrete rung strictly above `current-bitrate` on `:ladder`, capped at `:max-bitrate`."
  [{:keys [current-bitrate max-bitrate ladder]}]
  (let [cur (long current-bitrate)
        mx  (long max-bitrate)]
    (if (>= cur mx)
      mx
      (if-let [next-rung (some #(when (> (long %) cur) (long %)) ladder)]
        (min mx next-rung)
        mx))))

(def ^:private ladder-stage-waits-ms [15000 90000 300000])

(defn- descend-target-for-strategy
  [{:keys [strategy current-bitrate min-bitrate max-bitrate] :as state}]
  (let [cur (long current-bitrate)
        mn  (long min-bitrate)
        mx  (long max-bitrate)]
    (case (or strategy :hybrid)
      :hybrid      (logarithmic-descend-target state)
      :aimd        (max mn (long (Math/round (* (double cur) 0.65))))
      :ladder      (max mn (quot cur 3))
      :logarithmic (let [ratio (/ (double (- cur mn)) (double (max 1 (- mx mn))))
                         drop-b (long (Math/round (* (double (- cur mn)) (+ 0.12 (* 0.14 (Math/log1p ratio))))))]
                     (max mn (- cur (max 100000 drop-b))))
      cur)))

(defn- ascend-interval-for-strategy
  [{:keys [strategy ascend-interval-ms ascend-stage]}]
  (case (or strategy :hybrid)
    :hybrid      (long ascend-interval-ms)
    :aimd        8000
    :logarithmic 60000
    :ladder      (long (nth ladder-stage-waits-ms (min (long (or ascend-stage 0)) 2)))
    Long/MAX_VALUE))

(defn- ascend-target-for-strategy
  [{:keys [strategy current-bitrate max-bitrate] :as state}]
  (let [cur (long current-bitrate)
        mx  (long max-bitrate)]
    (case (or strategy :hybrid)
      :hybrid      (ladder-ascend-target state)
      :ladder      (ladder-ascend-target state)
      :aimd        (min mx (+ cur 220000))
      :logarithmic (min mx (+ cur 450000))
      cur)))

(defn step
  "Advance the DBR controller given a network observation at `now-ms`.
   Supports hot-swappable :strategy (:hybrid | :aimd | :logarithmic | :ladder | :off).
   `obs` keys:
     :congested? (optional explicit boolean)
     :send-ms    (optional frame send duration in ms; >= :congestion-send-ms triggers congestion)
   Returns {:state new-state :action (:descend | :ascend | :hold) :bitrate new-bps :prev-bitrate old-bps}."
  [state now-ms {:keys [congested? send-ms]}]
  (let [strat      (or (:strategy state) :hybrid)
        now        (long now-ms)
        cur        (long (:current-bitrate state))]
    (if (= strat :off)
      {:state state :action :hold :bitrate cur :prev-bitrate cur}
      (let [is-cong?   (boolean (or congested?
                                    (and (some? send-ms)
                                         (>= (long send-ms) (long (:congestion-send-ms state))))))
            last-chg   (:last-change-ms state)
            cooldown?  (and (some? last-chg)
                            (< (- now (long last-chg)) (long (:descend-cooldown-ms state))))]
        (if is-cong?
          ;; Congestion path (resets healthy streak & ladder ascend stage)
          (let [st-reset (assoc state :healthy-since-ms nil :ascend-stage 0)]
            (if (or cooldown? (<= cur (long (:min-bitrate state))))
              {:state st-reset :action :hold :bitrate cur :prev-bitrate cur}
              (let [next-bps (descend-target-for-strategy st-reset)]
                (if (< next-bps cur)
                  {:state        (-> st-reset
                                     (assoc :current-bitrate next-bps
                                            :last-change-ms now)
                                     (update :descend-count inc))
                   :action       :descend
                   :bitrate      next-bps
                   :prev-bitrate cur}
                  {:state st-reset :action :hold :bitrate cur :prev-bitrate cur}))))

          ;; Healthy path
          (let [healthy-since (or (:healthy-since-ms state) now)
                st-healthy    (assoc state :healthy-since-ms healthy-since)
                healthy-dur   (- now (long healthy-since))
                req-ms        (ascend-interval-for-strategy st-healthy)]
            (if (and (< cur (long (:max-bitrate state)))
                     (>= healthy-dur req-ms))
              (let [next-bps (ascend-target-for-strategy st-healthy)]
                (if (> next-bps cur)
                  {:state        (-> st-healthy
                                     (assoc :current-bitrate next-bps
                                            :last-change-ms now
                                            :healthy-since-ms now)
                                     (update :ascend-stage (fnil inc 0))
                                     (update :ascend-count inc))
                   :action       :ascend
                   :bitrate      next-bps
                   :prev-bitrate cur}
                  {:state st-healthy :action :hold :bitrate cur :prev-bitrate cur}))
              {:state st-healthy :action :hold :bitrate cur :prev-bitrate cur})))))))
