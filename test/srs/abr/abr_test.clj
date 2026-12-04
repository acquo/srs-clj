(ns srs.abr.abr-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.abr.algorithms :as abr]
            [srs.abr.flv-ses-sim :as flv-sim]
            [srs.abr.sim :as sim]))

(deftest abr-algorithms-unit-test
  (testing "Throughput-EWMA picks rung safely below EWMA * 0.85"
    (is (= 0 (abr/choose-throughput-ewma {:tput-history [500.0 500.0]})))
    (is (= 3 (abr/choose-throughput-ewma {:tput-history [4000.0 4000.0 4000.0]})))
    (is (= 4 (abr/choose-throughput-ewma {:tput-history [7000.0 7000.0]}))))

  (testing "BOLA scales monotonically with buffer occupancy"
    (let [low  (abr/choose-bola {:buffer-s 3.0})
          mid  (abr/choose-bola {:buffer-s 14.0})
          high (abr/choose-bola {:buffer-s 26.0})]
      (is (= 0 low))
      (is (<= low mid high))
      (is (= 4 high))))

  (testing "FastMPC balances high throughput vs low buffer rebuffer avoidance"
    (let [low-buf-low-bw   (abr/choose-fast-mpc {:tput-history [600.0 600.0] :buffer-s 2.0 :last-idx 0})
          high-buf-high-bw (abr/choose-fast-mpc {:tput-history [7000.0 7000.0] :buffer-s 18.0 :last-idx 3})]
      (is (= 0 low-buf-low-bw))
      (is (= 4 high-buf-high-bw)))))

(deftest abr-simulator-5-scenarios-test
  (testing "All 3 ABR algorithms complete all 5 downlink scenarios cleanly"
    (let [data (sim/run-all-scenarios)]
      (is (= 5 (count (:scenarios data))))
      (doseq [sc (:scenarios data)
              k  [:throughput :bola :mpc]]
        (let [r (get-in sc [:results k])]
          (is (= 90 (count (:series r))))
          (is (pos? (:avg_kbps r)))
          (is (>= (:rebuf_s r) 0.0))))
      ;; BOLA should keep rebuffering far lower than MPC under subway cliff & 4G oscillation
      (let [cliff    (nth (:scenarios data) 1)
            mobile4g (nth (:scenarios data) 2)]
        (is (<= (get-in cliff [:results :bola :rebuf_s]) 3.5))
        (is (< (get-in cliff [:results :bola :rebuf_s])
               (get-in cliff [:results :mpc :rebuf_s])))
        (is (zero? (get-in mobile4g [:results :bola :rebuf_s])))))))

(deftest http-flv-ses-vs-ces-test
  (testing "TikTok Live (SIGCOMM '26) HTTP-FLV SES beats CES on rebuffering, smoothness, and zero wasted overlap"
    (let [data (flv-sim/run-all-flv-scenarios)]
      (is (= 4 (count (:scenarios data))))
      (doseq [sc (:scenarios data)]
        (let [ces  (get-in sc [:results :ces])
              sesu (get-in sc [:results :ses_unbounded])
              sesb (get-in sc [:results :ses_bounded])]
          (is (zero? (:wasted_kb sesb)))
          (is (pos? (:wasted_kb ces)))
          (is (< (:rebuf_s sesb) (:rebuf_s ces)))
          (is (<= (:rebuf_s sesb) (:rebuf_s sesu)))
          (is (>= (:smooth_ratio_pct sesb) (:smooth_ratio_pct ces))))))))
