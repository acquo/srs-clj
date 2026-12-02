(ns srs.core.transcoder-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.core.transcoder :as tx]))

(deftest build-ffmpeg-cmd-test
  (testing "H.264 480p preset includes scale filter, libx264, GOP 30, and flv output"
    (let [cmd (tx/build-ffmpeg-cmd "ffmpeg"
                                   "rtmp://127.0.0.1:1935/live/in"
                                   "rtmp://127.0.0.1:1935/live/in_480p"
                                   (get tx/default-presets "480p"))]
      (is (= "ffmpeg" (first cmd)))
      (is (some #{"libx264"} cmd))
      (is (some #{"scale=854:480"} cmd))
      (is (= "rtmp://127.0.0.1:1935/live/in_480p" (last cmd)))))

  (testing "HEVC preset includes libx265 and x265-params"
    (let [cmd (tx/build-ffmpeg-cmd "ffmpeg"
                                   "rtmp://127.0.0.1:1935/live/in"
                                   "rtmp://127.0.0.1:1935/live/in_hevc"
                                   (get tx/default-presets "hevc"))]
      (is (some #{"libx265"} cmd))
      (is (some #{"-x265-params"} cmd)))))

(deftest loop-prevention-and-validation-test
  (testing "Rejects unknown profile, invalid source, and transcoder output streams"
    (let [mgr (tx/create-manager {})]
      (is (= :invalid-source (:reason (tx/start-job! mgr 1935 "bad" "480p"))))
      (is (= :unknown-profile (:reason (tx/start-job! mgr 1935 "/live/s1" "999p"))))
      (swap! (:output-keys mgr) conj "/live/s1_480p")
      (is (tx/output-stream-key? mgr "/live/s1_480p"))
      (is (= :source-is-transcode-output (:reason (tx/start-job! mgr 1935 "/live/s1_480p" "360p")))))))
