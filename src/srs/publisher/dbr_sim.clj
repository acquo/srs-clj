(ns srs.publisher.dbr-sim
  "Experimental simulator comparing Dynamic Bitrate algorithms and Frame-Dropping policies:
     - Strategies: Fixed Bitrate vs. Linear AIMD vs. Logarithmic Descend + Ladder Ascend
     - Drop modes: Naive single-frame drop vs. Whole-GOP drop (proving 0 corrupted frames)
   Run:
     clojure -M -m srs.publisher.dbr-sim"
  (:require [srs.publisher.dbr :as dbr]
            [srs.publisher.gop-dropper :as dropper]))

(defn bandwidth-profile-bps
  "Realistic 60-second live network bandwidth scenario (in bps):
     0..10s  : 4000 kbps (healthy)
     10..25s :  900 kbps (sudden severe congestion cliff)
     25..38s : 1800 kbps (partial recovery)
     38..60s : 4000 kbps (full recovery)"
  [t-ms]
  (cond
    (< t-ms 10000) 4000000
    (< t-ms 25000)  900000
    (< t-ms 38000) 1800000
    :else          4000000))

(defn- make-linear-controller
  [{:keys [min-bitrate max-bitrate]}]
  {:mode                :linear
   :min-bitrate         min-bitrate
   :max-bitrate         max-bitrate
   :current-bitrate     max-bitrate
   :last-change-ms      nil
   :healthy-since-ms    nil
   :descend-cooldown-ms 2000
   :ascend-interval-ms  5000})

(defn- step-strategy
  [strategy ctrl now-ms congested?]
  (case strategy
    :fixed
    {:state ctrl :action :hold :bitrate (:current-bitrate ctrl)}

    :linear
    (let [cur      (long (:current-bitrate ctrl))
          last-chg (:last-change-ms ctrl)
          cool?    (and last-chg (< (- now-ms (long last-chg)) 2000))]
      (if congested?
        (let [st (assoc ctrl :healthy-since-ms nil)]
          (if (or cool? (<= cur (long (:min-bitrate st))))
            {:state st :action :hold :bitrate cur}
            (let [nb (max (long (:min-bitrate st)) (- cur 300000))]
              {:state (assoc st :current-bitrate nb :last-change-ms now-ms)
               :action :descend :bitrate nb})))
        (let [hs (or (:healthy-since-ms ctrl) now-ms)
              st (assoc ctrl :healthy-since-ms hs)]
          (if (and (< cur (long (:max-bitrate st)))
                   (>= (- now-ms (long hs)) 5000))
            (let [nb (min (long (:max-bitrate st)) (+ cur 200000))]
              {:state (assoc st :current-bitrate nb :last-change-ms now-ms :healthy-since-ms now-ms)
               :action :ascend :bitrate nb})
            {:state st :action :hold :bitrate cur}))))

    :log-ladder
    (dbr/step ctrl now-ms {:congested? congested?})))

(defn- naive-enqueue
  "Naive FIFO dropper that drops a single oldest frame when full (causes broken P-frame references!)."
  [q pkt]
  (let [sz (long (:size pkt))
        q1 (if (>= (count (:frames q)) (long (:max-frames q)))
             (let [old (first (:frames q))]
               (-> q
                   (assoc :frames (subvec (:frames q) 1))
                   (update :total-bytes - (long (:size old)))
                   (update :dropped-frames inc)))
             q)]
    (-> q1
        (update :frames conj {:pkt pkt :size sz :keyframe? (:keyframe? pkt)})
        (update :total-bytes + sz))))

(defn simulate
  "Simulate 60s @ 30fps (1800 frames, GOP=30) under `bandwidth-profile-bps`.
   `strategy`: :fixed | :linear | :log-ladder
   `drop-mode`: :whole-gop | :naive"
  [{:keys [strategy drop-mode min-bitrate max-bitrate duration-sec fps gop-size]
    :or   {min-bitrate 500000 max-bitrate 3000000 duration-sec 60 fps 30 gop-size 30}}]
  (let [total-frames (* duration-sec fps)
        frame-ms     (/ 1000.0 fps)
        init-ctrl    (case strategy
                       :fixed      {:current-bitrate max-bitrate}
                       :linear     (make-linear-controller {:min-bitrate min-bitrate :max-bitrate max-bitrate})
                       :log-ladder (dbr/create-controller {:min-bitrate         min-bitrate
                                                           :max-bitrate         max-bitrate
                                                           :ladder              [500000 900000 1300000 1800000 2400000 3000000]
                                                           :descend-keep-ratio  0.6
                                                           :descend-cooldown-ms 2000
                                                           :ascend-interval-ms  5000}))
        init-q       (dropper/create-queue {:max-frames 45 :max-bytes (* 1500 1024)})]
    (loop [idx          0
           ctrl         init-ctrl
           q            init-q
           budget-bytes 0.0
           delivered    0
           corrupted    0
           last-ok-gop  -1
           last-ok-idx  -1
           lat-sum      0.0
           lat-max      0.0
           br-sum       0.0
           tx-bytes     0
           bw-bytes     0.0
           switches     0]
      (if (>= idx total-frames)
        {:strategy       strategy
         :drop-mode      drop-mode
         :total-frames   total-frames
         :delivered      delivered
         :dropped-frames (:dropped-frames q)
         :dropped-gops   (:dropped-gops q)
         :corrupted      corrupted
         :avg-bitrate-k  (Math/round (/ (/ br-sum total-frames) 1000.0))
         :avg-latency-ms (Math/round (/ lat-sum (max 1 delivered)))
         :max-latency-ms (Math/round lat-max)
         :util-pct       (Math/round (* 100.0 (/ (double tx-bytes) (max 1.0 bw-bytes))))
         :switches       switches}
        (let [now-ms   (long (Math/round (* idx frame-ms)))
              bw-bps   (double (bandwidth-profile-bps now-ms))
              tick-bw  (/ (* bw-bps (/ frame-ms 1000.0)) 8.0)
              cur-bps  (double (:current-bitrate ctrl))
              gop-id   (quot idx gop-size)
              kf?      (zero? (mod idx gop-size))
              ;; Keyframes are ~3x average frame size, P-frames ~0.93x
              avg-f-b  (/ cur-bps (* 8.0 fps))
              f-bytes  (long (Math/round (* avg-f-b (if kf? 3.0 0.93))))
              pkt      {:idx idx :gop-id gop-id :ts now-ms :keyframe? kf? :video? true :size f-bytes}
              q-enq    (if (= drop-mode :whole-gop)
                         (dropper/enqueue q pkt)
                         (naive-enqueue q pkt))
              ;; Transmit as many queued frames as current tick's bandwidth budget allows
              {:keys [q-after rem-budget sent-pkts bytes-sent]}
              (loop [cur-q q-enq
                     rem-b (+ budget-bytes tick-bw)
                     sent  []
                     bsent 0]
                (if-let [head (first (:frames cur-q))]
                  (let [h-sz (long (:size head))]
                    (if (>= rem-b h-sz)
                      (let [[p nq] (dropper/dequeue cur-q)]
                        (recur nq (- rem-b h-sz) (conj sent p) (+ bsent h-sz)))
                      {:q-after cur-q :rem-budget rem-b :sent-pkts sent :bytes-sent bsent}))
                  {:q-after cur-q :rem-budget (min rem-b (* 2.0 tick-bw)) :sent-pkts sent :bytes-sent bsent}))
              ;; Check decoded reference integrity for every delivered frame (detect 破圖!)
              [n-deliv n-corr n-gop n-idx n-lat-sum n-lat-max]
              (reduce (fn [[d c lg li ls lm] p]
                        (let [lat    (double (- now-ms (long (:ts p))))
                              broken? (and (not (:keyframe? p))
                                           (or (not= (:gop-id p) lg)
                                               (not= (dec (long (:idx p))) li)))
                              next-g (if (or (:keyframe? p) (not broken?)) (:gop-id p) -1)
                              next-i (if (or (:keyframe? p) (not broken?)) (:idx p) -1)]
                          [(inc d) (if broken? (inc c) c) next-g next-i (+ ls lat) (max lm lat)]))
                      [delivered corrupted last-ok-gop last-ok-idx lat-sum lat-max]
                      sent-pkts)
              ;; Congestion signal: queue latency > 350ms or queue depth > 12 frames or dropped frames
              q-lat-ms  (if (pos? bw-bps) (* 1000.0 (/ (* 8.0 (double (:total-bytes q-after))) bw-bps)) 0.0)
              congested? (or (> q-lat-ms 350.0)
                             (> (count (:frames q-after)) 12)
                             (> (:dropped-frames q-after) (:dropped-frames q)))
              {:keys [state action]} (step-strategy strategy ctrl now-ms congested?)]
          (recur (inc idx)
                 state
                 q-after
                 rem-budget
                 n-deliv
                 n-corr
                 n-gop
                 n-idx
                 n-lat-sum
                 n-lat-max
                 (+ br-sum cur-bps)
                 (+ tx-bytes bytes-sent)
                 (+ bw-bytes tick-bw)
                 (if (not= action :hold) (inc switches) switches)))))))

(defn run-comparison!
  []
  (let [cases [{:label "Fixed (No DBR) + Naive Drop"      :strategy :fixed      :drop-mode :naive}
               {:label "Fixed (No DBR) + Whole-GOP Drop"  :strategy :fixed      :drop-mode :whole-gop}
               {:label "Linear AIMD + Whole-GOP Drop"     :strategy :linear     :drop-mode :whole-gop}
               {:label "LogDescend+Ladder + Whole-GOP"    :strategy :log-ladder :drop-mode :whole-gop}]
        results (mapv #(assoc (simulate %) :label (:label %)) cases)]
    (println "\n=== Dynamic Bitrate + Whole-GOP Drop Experiment (60s @ 30fps, 4000k -> 900k -> 1800k -> 4000k) ===\n")
    (println (format "%-32s | %8s | %9s | %7s | %9s | %9s | %8s"
                     "Strategy" "Avg kbps" "Delivered" "DropGOP" "Corrupted" "Avg/Max ms" "Switches"))
    (println (apply str (repeat 102 "-")))
    (doseq [r results]
      (println (format "%-32s | %8d | %4d/%-4d | %7d | %9d | %4d/%-4d | %8d"
                       (:label r)
                       (:avg-bitrate-k r)
                       (:delivered r) (:total-frames r)
                       (:dropped-gops r)
                       (:corrupted r)
                       (:avg-latency-ms r) (:max-latency-ms r)
                       (:switches r))))
    results))

(defn -main [& _]
  (run-comparison!))
