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
  [{:keys [min-bitrate max-bitrate initial-bitrate ladder ladder-rungs
           descend-keep-ratio min-descend-step descend-cooldown-ms
           ascend-interval-ms congestion-send-ms]
    :or   {min-bitrate         400000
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
    {:min-bitrate         mn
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

(defn step
  "Advance the DBR controller given a network observation at `now-ms`.
   `obs` keys:
     :congested? (optional explicit boolean)
     :send-ms    (optional frame send duration in ms; >= :congestion-send-ms triggers congestion)
   Returns {:state new-state :action (:descend | :ascend | :hold) :bitrate new-bps :prev-bitrate old-bps}."
  [state now-ms {:keys [congested? send-ms]}]
  (let [now        (long now-ms)
        cur        (long (:current-bitrate state))
        is-cong?   (boolean (or congested?
                                (and (some? send-ms)
                                     (>= (long send-ms) (long (:congestion-send-ms state))))))
        last-chg   (:last-change-ms state)
        cooldown?  (and (some? last-chg)
                        (< (- now (long last-chg)) (long (:descend-cooldown-ms state))))]
    (if is-cong?
      ;; Congestion path -> Logarithmic Descend (always resets healthy recovery streak!)
      (let [st-reset (assoc state :healthy-since-ms nil)]
        (if (or cooldown? (<= cur (long (:min-bitrate state))))
          {:state st-reset :action :hold :bitrate cur :prev-bitrate cur}
          (let [next-bps (logarithmic-descend-target st-reset)]
            (if (< next-bps cur)
              {:state        (-> st-reset
                                 (assoc :current-bitrate next-bps
                                        :last-change-ms now)
                                 (update :descend-count inc))
               :action       :descend
               :bitrate      next-bps
               :prev-bitrate cur}
              {:state st-reset :action :hold :bitrate cur :prev-bitrate cur}))))

      ;; Healthy path -> Ladder Ascend after sustained healthy window
      (let [healthy-since (or (:healthy-since-ms state) now)
            st-healthy    (assoc state :healthy-since-ms healthy-since)
            healthy-dur   (- now (long healthy-since))]
        (if (and (< cur (long (:max-bitrate state)))
                 (>= healthy-dur (long (:ascend-interval-ms state))))
          (let [next-bps (ladder-ascend-target st-healthy)]
            (if (> next-bps cur)
              {:state        (-> st-healthy
                                 (assoc :current-bitrate next-bps
                                        :last-change-ms now
                                        :healthy-since-ms now)
                                 (update :ascend-count inc))
               :action       :ascend
               :bitrate      next-bps
               :prev-bitrate cur}
              {:state st-healthy :action :hold :bitrate cur :prev-bitrate cur}))
          {:state st-healthy :action :hold :bitrate cur :prev-bitrate cur})))))
