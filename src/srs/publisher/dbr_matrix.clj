(ns srs.publisher.dbr-matrix
  "Comprehensive 3-Strategy x 5-Scenario Dynamic Bitrate + Whole-GOP Drop experimental benchmark.
   Strategies:
     1. :logarithmic — Gentle logarithmic descend + periodic 60s steady recovery
     2. :ladder      — Aggressive cut-by-2/3 on congestion + staged 15s -> 90s -> 300s ladder ascend
     3. :aimd        — Multiplicative Decrease (x0.65) + Additive Increase (+200 kbps / 8s)
   All strategies use Whole-GOP Drop (srs.publisher.gop-dropper) guaranteeing 0 corrupted frames."
  (:require [clojure.data.json :as json]
            [srs.publisher.gop-dropper :as dropper]))

(def ^:const min-bps 400000)
(def ^:const max-bps 3000000)
(def ^:const duration-sec 360) ;; 6 minutes so 15s -> 90s -> 300s and 60s intervals play out authentically
(def ^:const fps 30)
(def ^:const gop-size 30)

(def ladder-rungs [400000 750000 1150000 1650000 2250000 3000000])
(def ladder-wait-ms [15000 90000 300000])

;; ---------------------------------------------------------------------------
;; 1. Five Realistic Network Scenarios (360 seconds each, returning bps)
;; ---------------------------------------------------------------------------

(def scenarios
  [{:id          "jitter"
    :name        "1. 穩中帶偶發抖動"
    :short       "偶發抖動"
    :desc        "頻寬多半充足 (3500 kbps)，僅偶爾出現 4 次短暫 2.5 秒延遲突波 / 阻塞 (700 kbps)"
    :expected    "對數下降 > AIMD > 階梯爬升"
    :bw-fn       (fn [t-s]
                   (if (or (<= 40.0 t-s 42.5)
                           (<= 110.0 t-s 112.5)
                           (<= 200.0 t-s 202.5)
                           (<= 290.0 t-s 292.5))
                     700000
                     3500000))}
   {:id          "shared"
    :name        "2. 共享頻寬、起伏探測"
    :short       "共享起伏"
    :desc        "可用頻寬隨他人搶頻寬上下波動 (1100 ~ 3200 kbps 週期起伏)，非極端斷續"
    :expected    "AIMD > 對數下降 > 階梯爬升"
    :bw-fn       (fn [t-s]
                   ;; Smooth wave + competing stream step shifts
                   (let [wave (+ 2150000.0 (* 950000.0 (Math/sin (/ (* 2.0 Math/PI t-s) 75.0))))
                         step (cond
                                (<= 55.0 t-s 85.0)   -350000.0
                                (<= 170.0 t-s 205.0) -400000.0
                                (<= 260.0 t-s 285.0)  250000.0
                                :else                 0.0)]
                     (long (max 950000.0 (min 3400000.0 (+ wave step))))))}
   {:id          "weak"
    :name        "3. 弱網、劇烈波動 / 掉速"
    :short       "弱網掉速"
    :desc        "可用頻寬常低於目標碼率，反覆出現驟降 (3000 → 550 → 1400 → 500 → 1500 → 550 kbps)"
    :expected    "階梯爬升 > AIMD > 對數下降"
    :bw-fn       (fn [t-s]
                   (cond
                     (< t-s 15.0)  3000000
                     (< t-s 45.0)   550000
                     (< t-s 75.0)  1450000
                     (< t-s 115.0)  500000
                     (< t-s 145.0) 1550000
                     (< t-s 190.0)  480000
                     (< t-s 225.0) 1350000
                     (< t-s 270.0)  550000
                     (< t-s 310.0) 1600000
                     :else          600000))}
   {:id          "recovery"
    :name        "4. 頻寬剛恢復、需摸上限"
    :short       "恢復摸頂"
    :desc        "前 30 秒弱網 (550 kbps) 壓低碼率後，t=30s 起恢復至 3500 kbps，觀察回升速度"
    :expected    "AIMD > 對數下降 > 階梯爬升"
    :bw-fn       (fn [t-s]
                   (if (< t-s 30.0) 550000 3500000))}
   {:id          "blackout"
    :name        "5. 極端斷流 / 瞬間歸零"
    :short       "極端斷流"
    :desc        "正常 3500 kbps 中遭遇兩次 8 秒極端斷流 (進電梯/切基地台，頻寬歸零至 20 kbps)"
    :expected    "三者皆靠 Whole-GOP Drop 保底 (0 破圖)"
    :bw-fn       (fn [t-s]
                   (if (or (<= 60.0 t-s 68.0)
                           (<= 180.0 t-s 188.0))
                     20000
                     3500000))}])

;; ---------------------------------------------------------------------------
;; 2. Three Independent DBR Strategies
;; ---------------------------------------------------------------------------

(defn init-strategy [strategy]
  {:strategy       strategy
   :bitrate        max-bps
   :last-change-ms -999999
   :healthy-since  nil
   :ascend-stage   0
   :descents       0
   :ascends        0})

(defn next-ladder-rung [cur-bps]
  (or (first (filter #(> (long %) (long cur-bps)) ladder-rungs))
      max-bps))

(defn step-strategy
  "Evaluate one DBR strategy at `now-ms` given `congested?`."
  [{:keys [strategy bitrate last-change-ms healthy-since ascend-stage] :as st} now-ms congested?]
  (let [cur (long bitrate)
        dt  (- (long now-ms) (long last-change-ms))]
    (case strategy
      ;; 1) Logarithmic Descend: gentle log step-down (preserves quality on jitter) + steady 60s recovery
      :logarithmic
      (if congested?
        (if (and (> cur min-bps) (>= dt 3000))
          (let [ratio  (/ (double (- cur min-bps)) (double (- max-bps min-bps)))
                ;; Gentle logarithmic drop: ~12-18% of excess above min
                drop-b (long (Math/round (* (double (- cur min-bps)) (+ 0.12 (* 0.14 (Math/log1p ratio))))))
                next-b (max min-bps (- cur (max 100000 drop-b)))]
            (-> st
                (assoc :bitrate next-b :last-change-ms now-ms :healthy-since nil)
                (update :descents inc)))
          (assoc st :healthy-since nil))
        (let [hs (or healthy-since now-ms)]
          (if (and (< cur max-bps) (>= (- (long now-ms) (long hs)) 60000))
            (let [next-b (min max-bps (+ cur 450000))]
              (-> st
                  (assoc :bitrate next-b :last-change-ms now-ms :healthy-since now-ms)
                  (update :ascends inc)))
            (assoc st :healthy-since hs))))

      ;; 2) Ladder Ascend: aggressive cut by 2/3 on congestion + staged 15s -> 90s -> 300s recovery
      :ladder
      (if congested?
        (if (and (> cur min-bps) (>= dt 4000))
          (let [next-b (max min-bps (quot cur 3))] ;; cut 2/3 immediately!
            (-> st
                (assoc :bitrate next-b :last-change-ms now-ms :healthy-since nil :ascend-stage 0)
                (update :descents inc)))
          (assoc st :healthy-since nil))
        (let [hs       (or healthy-since now-ms)
              wait-req (nth ladder-wait-ms (min (long ascend-stage) (dec (count ladder-wait-ms))))]
          (if (and (< cur max-bps) (>= (- (long now-ms) (long hs)) (long wait-req)))
            (let [next-b (next-ladder-rung cur)]
              (-> st
                  (assoc :bitrate next-b
                         :last-change-ms now-ms
                         :healthy-since now-ms
                         :ascend-stage (inc (long ascend-stage)))
                  (update :ascends inc)))
            (assoc st :healthy-since hs))))

      ;; 3) AIMD: Multiplicative Decrease (x0.65) + Additive Increase (+220 kbps every 8s)
      :aimd
      (if congested?
        (if (and (> cur min-bps) (>= dt 3000))
          (let [next-b (max min-bps (long (Math/round (* (double cur) 0.65))))]
            (-> st
                (assoc :bitrate next-b :last-change-ms now-ms :healthy-since nil)
                (update :descents inc)))
          (assoc st :healthy-since nil))
        (let [hs (or healthy-since now-ms)]
          (if (and (< cur max-bps) (>= (- (long now-ms) (long hs)) 8000))
            (let [next-b (min max-bps (+ cur 220000))]
              (-> st
                  (assoc :bitrate next-b :last-change-ms now-ms :healthy-since now-ms)
                  (update :ascends inc)))
            (assoc st :healthy-since hs)))))))

;; ---------------------------------------------------------------------------
;; 3. Whole-GOP Simulation Engine (360s @ 30fps, 1s sample snapshots)
;; ---------------------------------------------------------------------------

(defn run-cell [scenario strategy]
  (let [bw-fn        (:bw-fn scenario)
        total-frames (* duration-sec fps)
        frame-ms     (/ 1000.0 fps)
        init-q       (dropper/create-queue {:max-frames 45 :max-bytes (* 1500 1024)})]
    (loop [idx          0
           ctrl         (init-strategy strategy)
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
           recov-t      nil
           series       []]
      (if (>= idx total-frames)
        (let [avg-kbps (Math/round (/ (/ br-sum total-frames) 1000.0))
              avg-lat  (Math/round (/ lat-sum (max 1 delivered)))
              max-lat  (Math/round lat-max)
              dgops    (:dropped-gops q)
              dframes  (:dropped-frames q)
              util-pct (Math/round (* 100.0 (/ (double tx-bytes) (max 1.0 bw-bytes))))]
          {:strategy       (name strategy)
           :avg_kbps       avg-kbps
           :avg_latency_ms avg-lat
           :max_latency_ms max-lat
           :delivered      delivered
           :total_frames   total-frames
           :dropped_gops   dgops
           :dropped_frames dframes
           :corrupted      corrupted
           :util_pct       util-pct
           :descents       (:descents ctrl)
           :ascends        (:ascends ctrl)
           :recovery_s     recov-t
           :series         series})
        (let [now-ms   (long (Math/round (* idx frame-ms)))
              t-s      (/ (double now-ms) 1000.0)
              bw-bps   (double (bw-fn t-s))
              tick-bw  (/ (* bw-bps (/ frame-ms 1000.0)) 8.0)
              cur-bps  (double (:bitrate ctrl))
              gop-id   (quot idx gop-size)
              kf?      (zero? (mod idx gop-size))
              avg-f-b  (/ cur-bps (* 8.0 fps))
              f-bytes  (long (Math/round (* avg-f-b (if kf? 2.8 0.94))))
              pkt      {:idx idx :gop-id gop-id :ts now-ms :keyframe? kf? :video? true :size f-bytes}
              q-enq    (dropper/enqueue q pkt)
              {:keys [q-after rem-budget sent-pkts bytes-sent]}
              (loop [cur-q q-enq rem-b (+ budget-bytes tick-bw) sent [] bsent 0]
                (if-let [head (first (:frames cur-q))]
                  (let [h-sz (long (:size head))]
                    (if (>= rem-b h-sz)
                      (let [[p nq] (dropper/dequeue cur-q)]
                        (recur nq (- rem-b h-sz) (conj sent p) (+ bsent h-sz)))
                      {:q-after cur-q :rem-budget rem-b :sent-pkts sent :bytes-sent bsent}))
                  {:q-after cur-q :rem-budget (min rem-b (* 2.0 tick-bw)) :sent-pkts sent :bytes-sent bsent}))
              [n-deliv n-corr n-gop n-idx n-lat-sum n-lat-max]
              (reduce (fn [[d c lg li ls lm] p]
                        (let [lat     (double (- now-ms (long (:ts p))))
                              broken? (and (not (:keyframe? p))
                                           (or (not= (:gop-id p) lg)
                                               (not= (dec (long (:idx p))) li)))
                              next-g  (if (or (:keyframe? p) (not broken?)) (:gop-id p) -1)
                              next-i  (if (or (:keyframe? p) (not broken?)) (:idx p) -1)]
                          [(inc d) (if broken? (inc c) c) next-g next-i (+ ls lat) (max lm lat)]))
                      [delivered corrupted last-ok-gop last-ok-idx lat-sum lat-max]
                      sent-pkts)
              q-lat-ms   (if (> bw-bps 50000.0)
                           (* 1000.0 (/ (* 8.0 (double (:total-bytes q-after))) bw-bps))
                           (if (pos? (count (:frames q-after))) 2500.0 0.0))
              congested? (or (> q-lat-ms 350.0)
                             (> (count (:frames q-after)) 14)
                             (> (:dropped-frames q-after) (:dropped-frames q)))
              next-ctrl  (step-strategy ctrl now-ms congested?)
              ;; Track time to recover to >= 2700 kbps (90% of max) after t=30s in recovery scenario
              next-recov (if (and (= (:id scenario) "recovery")
                                  (nil? recov-t)
                                  (> t-s 30.0)
                                  (>= (long (:bitrate next-ctrl)) 2700000))
                           (Math/round (- t-s 30.0))
                           recov-t)
              ;; Sample every 2 seconds (180 points per 360s curve) for sleek, fast HTML charts
              next-ser   (if (zero? (mod idx (* 2 fps)))
                           (conj series {:t   (int t-s)
                                         :bw  (quot (long bw-bps) 1000)
                                         :br  (quot (long (:bitrate next-ctrl)) 1000)
                                         :lat (Math/round (min 3500.0 q-lat-ms))
                                         :dg  (:dropped-gops q-after)})
                           series)]
          (recur (inc idx) next-ctrl q-after rem-budget
                 n-deliv n-corr n-gop n-idx n-lat-sum n-lat-max
                 (+ br-sum cur-bps) (+ tx-bytes (long bytes-sent)) (+ bw-bytes tick-bw)
                 next-recov next-ser))))))

(defn run-full-matrix []
  (mapv (fn [sc]
          {:id       (:id sc)
           :name     (:name sc)
           :short    (:short sc)
           :desc     (:desc sc)
           :expected (:expected sc)
           :results  {:logarithmic (run-cell sc :logarithmic)
                      :ladder      (run-cell sc :ladder)
                      :aimd        (run-cell sc :aimd)}})
        scenarios))

(defn -main [& [out-json]]
  (let [matrix (run-full-matrix)]
    (println "\n=== 3-Strategy x 5-Scenario Matrix (360s each, Whole-GOP Drop) ===")
    (doseq [sc matrix]
      (println (str "\n[" (:name sc) "] (預期: " (:expected sc) ")"))
      (doseq [k [:logarithmic :ladder :aimd]]
        (let [r (get-in sc [:results k])]
          (println (format "  %-12s | avg=%4d kbps | avgLat=%3dms maxLat=%4dms | dropGOP=%2d | corr=%d | sw=%2d/%2d%s"
                           (name k) (:avg_kbps r) (:avg_latency_ms r) (:max_latency_ms r)
                           (:dropped_gops r) (:corrupted r) (:descents r) (:ascends r)
                           (if (:recovery_s r) (str " | recov=" (:recovery_s r) "s") ""))))))
    (when out-json
      (spit out-json (json/write-str {:generated_at (str (java.time.Instant/now))
                                      :duration_sec duration-sec
                                      :scenarios    matrix}))
      (println "\nWrote matrix JSON to:" out-json))))
