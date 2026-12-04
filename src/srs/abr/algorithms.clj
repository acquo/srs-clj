(ns srs.abr.algorithms
  "Classic HLS / DASH Client-Side Pull ABR Algorithms:
     1. Throughput-EWMA  — Exponentially Weighted Moving Average throughput × safety factor
     2. BOLA             — Buffer-Occupancy-Based Lyapunov Algorithm (Spiteri et al., INFOCOM 2016; dash.js default)
     3. FastMPC          — Model Predictive Control (Yin et al., SIGCOMM 2015) with harmonic-mean predictor"
  (:refer-clojure :exclude [name]))

(set! *warn-on-reflection* true)

;; Standard 5-rung HLS / DASH Bitrate Ladder (kbps): 240p, 360p, 480p, 720p, 1080p
(def default-ladder [400 800 1500 3000 5500])

;; Standard SIGCOMM 2015 Linear QoE weights (Yin et al., MPC)
(def ^:const qoe-rebuf-penalty 4.3)   ;; penalty per second of rebuffering (in Mbps-eq)
(def ^:const qoe-smooth-penalty 1.0)  ;; penalty per Mbps of bitrate switch magnitude

(defn highest-rung-below
  "Return the index of the highest rung in `ladder` <= `target-kbps` (minimum 0)."
  ^long [ladder ^double target-kbps]
  (let [n (count ladder)]
    (loop [i (dec n)]
      (cond
        (<= i 0) 0
        (<= (double (nth ladder i)) target-kbps) i
        :else (recur (dec i))))))

(defn harmonic-mean
  "Conservative bandwidth predictor used by FastMPC (Yin et al., SIGCOMM 2015)."
  ^double [xs]
  (let [valid (filter #(> (double %) 1.0) xs)
        cnt   (count valid)]
    (if (zero? cnt)
      (double (first default-ladder))
      (/ (double cnt)
         (double (reduce (fn [^double acc ^double x] (+ acc (/ 1.0 x))) 0.0 valid))))))

;; ---------------------------------------------------------------------------
;; 1. Throughput-EWMA ABR
;; ---------------------------------------------------------------------------

(defn choose-throughput-ewma
  "Select next bitrate index using EWMA throughput × safety factor (0.85)."
  [{:keys [ladder tput-history safety alpha]
    :or   {ladder default-ladder safety 0.85 alpha 0.35}}]
  (if (empty? tput-history)
    0
    (let [ewma (reduce (fn [^double acc ^double v]
                         (+ (* (double alpha) v) (* (- 1.0 (double alpha)) acc)))
                       (double (first tput-history))
                       (rest tput-history))]
      (highest-rung-below ladder (* ewma (double safety))))))

;; ---------------------------------------------------------------------------
;; 2. BOLA (Buffer-Occupancy-Based Lyapunov Algorithm, Spiteri et al. 2016)
;; ---------------------------------------------------------------------------

(defn choose-bola
  "BOLA (dash.js default): pure buffer-based Lyapunov optimization.
   Maximizes (V * (v_m + gamma*p) - Q) / S_m over ladder rungs m."
  [{:keys [ladder buffer-s seg-dur-s max-buffer-s reservoir-s]
    :or   {ladder default-ladder seg-dur-s 2.0 max-buffer-s 26.0 reservoir-s 4.0}}]
  (let [s0      (double (first ladder))
        smax    (double (peek ladder))
        vmax    (Math/log (/ smax s0))
        ;; Choose gamma*p so lowest rung is preferred at reservoir-s and highest at max-buffer-s
        gp      (/ (- (* (double max-buffer-s) 0.0) (* (double reservoir-s) vmax))
                   (max 1.0 (- (double reservoir-s) (double max-buffer-s))))
        ;; Actually standard BOLA formula: Q_max = V * (v_max + gamma*p), Q_min = V * gamma*p
        ;; => V = (Q_max - Q_min) / v_max, gamma*p = Q_min / V
        V       (/ (- (double max-buffer-s) (double reservoir-s)) (max 0.01 vmax))
        gamma-p (/ (double reservoir-s) V)
        Q       (double buffer-s)
        n       (count ladder)]
    (if (<= Q (double reservoir-s))
      0
      (loop [i 0 best-i 0 best-score Double/NEGATIVE_INFINITY]
        (if (>= i n)
          best-i
          (let [sm    (double (nth ladder i))
                vm    (Math/log (/ sm s0))
                score (/ (- (* V (+ vm gamma-p)) Q) sm)]
            (if (> score best-score)
              (recur (inc i) i score)
              (recur (inc i) best-i best-score))))))))

;; ---------------------------------------------------------------------------
;; 3. FastMPC (Model Predictive Control, Yin et al., SIGCOMM 2015)
;; ---------------------------------------------------------------------------

(defn choose-fast-mpc
  "FastMPC: predicts future throughput via harmonic mean of last 5 segments,
   then runs a 4-step lookahead dynamic search maximizing linear SIGCOMM QoE."
  [{:keys [ladder tput-history buffer-s last-idx seg-dur-s max-buffer-s rtt-s]
    :or   {ladder default-ladder seg-dur-s 2.0 max-buffer-s 30.0 rtt-s 0.04}}]
  (let [recent   (take-last 5 tput-history)
        c-hat    (if (empty? recent)
                   (double (first ladder))
                   (* 0.92 (harmonic-mean recent))) ;; slight conservative discount like robustMPC
        n        (count ladder)
        seg-d    (double seg-dur-s)
        max-b    (double max-buffer-s)
        rtt      (double rtt-s)
        prev-idx (int (or last-idx 0))
        ;; Recursive 4-step horizon search (5^4 = 625 leaves, <0.2ms!)
        eval-rec (fn eval-rec [^long depth ^double buf ^long prev-i]
                   (if (zero? depth)
                     0.0
                     (loop [i 0 best Double/NEGATIVE_INFINITY]
                       (if (>= i n)
                         best
                         (let [br       (double (nth ladder i))
                               prev-br  (double (nth ladder prev-i))
                               dl-time  (+ rtt (/ (* br seg-d) (max 10.0 c-hat)))
                               rebuf    (max 0.0 (- dl-time buf))
                               next-buf (min max-b (+ (max 0.0 (- buf dl-time)) seg-d))
                               step-qoe (- (/ br 1000.0)
                                           (* qoe-rebuf-penalty rebuf)
                                           (* qoe-smooth-penalty (/ (Math/abs (- br prev-br)) 1000.0)))
                               total    (+ step-qoe (double (eval-rec (dec depth) next-buf i)))]
                           (recur (inc i) (if (> total best) total best)))))))]
    ;; Pick first step i that maximizes total 4-step QoE
    (loop [i 0 best-i 0 best-qoe Double/NEGATIVE_INFINITY]
      (if (>= i n)
        best-i
        (let [br       (double (nth ladder i))
              prev-br  (double (nth ladder prev-idx))
              dl-time  (+ rtt (/ (* br seg-d) (max 10.0 c-hat)))
              rebuf    (max 0.0 (- dl-time (double buffer-s)))
              next-buf (min max-b (+ (max 0.0 (- (double buffer-s) dl-time)) seg-d))
              step-qoe (- (/ br 1000.0)
                          (* qoe-rebuf-penalty rebuf)
                          (* qoe-smooth-penalty (/ (Math/abs (- br prev-br)) 1000.0)))
              total    (+ step-qoe (double (eval-rec 3 next-buf i)))]
          (if (> total best-qoe)
            (recur (inc i) i total)
            (recur (inc i) best-i best-qoe)))))))

(defn select-rung
  "Unified dispatch for ABR algorithms (:throughput, :bola, :mpc)."
  [algo ctx]
  (case algo
    :throughput (choose-throughput-ewma ctx)
    :bola       (choose-bola ctx)
    :mpc        (choose-fast-mpc ctx)
    (throw (ex-info (str "Unknown ABR algorithm: " algo) {:algo algo}))))
