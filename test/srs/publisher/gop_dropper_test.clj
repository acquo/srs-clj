(ns srs.publisher.gop-dropper-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.publisher.dbr-sim :as sim]
            [srs.publisher.gop-dropper :as dropper]))

(deftest whole-gop-drop-zero-corrupted-frames-test
  (testing "Dropping on overflow removes an entire GOP, preserves seq-hdr, and leaves 0 orphaned P-frames"
    (let [q0      (dropper/create-queue {:max-frames 6 :max-bytes 100000})
          seq-hdr {:seq-hdr? true :size 30 :id :seq}
          ;; GOP 0: kf0, p0a, p0b
          gop0    [{:keyframe? true  :video? true :size 100 :id :kf0 :gop 0}
                   {:keyframe? false :video? true :size 50  :id :p0a :gop 0}
                   {:keyframe? false :video? true :size 50  :id :p0b :gop 0}]
          ;; GOP 1: kf1, p1a, p1b
          gop1    [{:keyframe? true  :video? true :size 100 :id :kf1 :gop 1}
                   {:keyframe? false :video? true :size 50  :id :p1a :gop 1}
                   {:keyframe? false :video? true :size 50  :id :p1b :gop 1}]
          q-after (reduce dropper/enqueue q0 (concat [seq-hdr] gop0 gop1))
          ids     (mapv #(get-in % [:pkt :id]) (:frames q-after))]
      ;; Sequence header MUST be preserved
      (is (= :seq (first ids)))
      ;; Entire GOP 0 (kf0, p0a, p0b) dropped cleanly; GOP 1 is 100% intact starting from kf1!
      (is (= [:seq :kf1 :p1a :p1b] ids))
      (is (= 1 (:dropped-gops q-after)))
      (is (= 3 (:dropped-frames q-after))))))

(deftest awaiting-keyframe-skips-orphaned-p-frames-test
  (testing "When a single incomplete GOP overflows, remaining P-frames are skipped until next keyframe"
    (let [q0 (dropper/create-queue {:max-frames 3 :max-bytes 100000})
          pkts [{:keyframe? true  :video? true :size 100 :id :kf0}
                {:keyframe? false :video? true :size 50  :id :p0a}
                {:keyframe? false :video? true :size 50  :id :p0b}
                ;; Overflow on p0c -> drops entire GOP 0 and sets awaiting-keyframe? = true
                {:keyframe? false :video? true :size 50  :id :p0c}
                ;; Another P-frame of GOP 0 -> MUST also be skipped!
                {:keyframe? false :video? true :size 50  :id :p0d}
                ;; New clean keyframe GOP 1 -> resumes cleanly!
                {:keyframe? true  :video? true :size 100 :id :kf1}
                {:keyframe? false :video? true :size 50  :id :p1a}]
          q-end (reduce dropper/enqueue q0 pkts)
          ids   (mapv #(get-in % [:pkt :id]) (:frames q-end))]
      (is (= [:kf1 :p1a] ids))
      (is (false? (:awaiting-keyframe? q-end)))
      (is (= 1 (:dropped-gops q-end))))))

(deftest experiment-whole-gop-guarantees-zero-corruption-test
  (testing "In 60s congestion simulation, Whole-GOP drop yields 0 corrupted frames while Naive drop corrupts frames"
    (let [naive-res (sim/simulate {:strategy :fixed      :drop-mode :naive})
          log-res   (sim/simulate {:strategy :log-ladder :drop-mode :whole-gop})]
      (is (pos? (:corrupted naive-res)))
      (is (= 0 (:corrupted log-res)))
      (is (> (:delivered log-res) (:delivered naive-res)))
      (is (< (:dropped-frames log-res) (:dropped-frames naive-res))))))
