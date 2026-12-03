(ns srs.publisher.dbr-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.player.mf-decoder :as mf]
            [srs.publisher.dbr :as dbr]
            [srs.publisher.dxgi-capture :as dxgi]
            [srs.publisher.mf-encoder :as enc]
            [srs.publisher.mf-hw-encoder :as hw-enc]
            [srs.publisher.nvenc :as nvenc]
            [srs.publisher.repl :as pub-repl]
            [srs.publisher.sender :as sender]
            [srs.publisher.throttle-proxy :as proxy])
  (:import [java.lang.foreign Arena]))

(deftest logarithmic-descend-curve-test
  (testing "Drops aggressively at first, then diminishes logarithmically down to min-bitrate"
    (let [c0 (dbr/create-controller {:min-bitrate         500000
                                     :max-bitrate         4000000
                                     :descend-keep-ratio  0.6
                                     :min-descend-step    100000
                                     :descend-cooldown-ms 2000})
          r1 (dbr/step c0 0 {:congested? true})
          ;; Within cooldown (1000ms < 2000ms): must hold
          r-cool (dbr/step (:state r1) 1000 {:congested? true})
          r2 (dbr/step (:state r-cool) 2000 {:congested? true})
          r3 (dbr/step (:state r2) 4000 {:congested? true})
          r4 (dbr/step (:state r3) 6000 {:congested? true})
          d1 (- 4000000 (:bitrate r1))
          d2 (- (:bitrate r1) (:bitrate r2))
          d3 (- (:bitrate r2) (:bitrate r3))]
      (is (= :descend (:action r1)))
      (is (= 2600000 (:bitrate r1))) ;; 500k + 3500k * 0.6 = 2600k
      (is (= :hold (:action r-cool)))
      (is (= :descend (:action r2)))
      (is (= 1760000 (:bitrate r2))) ;; 500k + 2100k * 0.6 = 1760k
      (is (= :descend (:action r3)))
      (is (= 1256000 (:bitrate r3))) ;; 500k + 1260k * 0.6 = 1256k
      ;; Logarithmic property: each drop is strictly smaller than the previous drop
      (is (> d1 d2 d3))
      (is (< (:bitrate r4) (:bitrate r3)))
      ;; Repeated congestion eventually clamps cleanly at min-bitrate (500k)
      (let [final (reduce (fn [st t] (:state (dbr/step st t {:congested? true})))
                          (:state r4)
                          (range 8000 30000 2000))]
        (is (= 500000 (:current-bitrate final)))))))

(deftest ladder-ascend-recovery-test
  (testing "Climbs strictly one ladder rung per sustained healthy interval up to max-bitrate"
    (let [c0 (dbr/create-controller {:min-bitrate        500000
                                     :max-bitrate        2500000
                                     :initial-bitrate    500000
                                     :ladder             [500000 900000 1300000 1800000 2500000]
                                     :ascend-interval-ms 5000})
          ;; Start healthy at t=0
          s0 (:state (dbr/step c0 0 {:send-ms 10}))
          ;; Still healthy at t=4000 (< 5000): must hold
          h1 (dbr/step s0 4000 {:send-ms 10})
          ;; At t=5000: ascends 500k -> 900k (1 rung)
          a1 (dbr/step (:state h1) 5000 {:send-ms 10})
          ;; At t=10000: ascends 900k -> 1300k
          a2 (dbr/step (:state a1) 10000 {:send-ms 10})
          ;; At t=15000: ascends 1300k -> 1800k
          a3 (dbr/step (:state a2) 15000 {:send-ms 10})
          ;; At t=20000: ascends 1800k -> 2500k (max)
          a4 (dbr/step (:state a3) 20000 {:send-ms 10})
          ;; At t=25000: already at max, holds
          a5 (dbr/step (:state a4) 25000 {:send-ms 10})]
      (is (= :hold (:action h1)))
      (is (= :ascend (:action a1)))
      (is (= 900000 (:bitrate a1)))
      (is (= 1300000 (:bitrate a2)))
      (is (= 1800000 (:bitrate a3)))
      (is (= 2500000 (:bitrate a4)))
      (is (= :hold (:action a5))))))

(deftest asymmetric-congestion-and-recovery-test
  (testing "Congestion during recovery resets healthy timer and triggers Logarithmic Descend"
    (let [c0 (dbr/create-controller {:min-bitrate         400000
                                     :max-bitrate         2000000
                                     :ladder              [400000 800000 1200000 1600000 2000000]
                                     :descend-cooldown-ms 2000
                                     :ascend-interval-ms  5000
                                     :congestion-send-ms  100})
          ;; Congested at t=0 -> 2000k drops to 1360k (400k + 1600k*0.6)
          d1 (dbr/step c0 0 {:send-ms 180})
          ;; Healthy at t=1000..5000 (4s healthy, not yet 5s)
          h1 (dbr/step (:state d1) 1000 {:send-ms 15})
          h2 (dbr/step (:state h1) 5000 {:send-ms 15})
          ;; Healthy at t=6000 (5s since t=1000) -> Ladder ascends 1360k -> 1600k!
          a1 (dbr/step (:state h2) 6000 {:send-ms 15})]
      (is (= :descend (:action d1)))
      (is (= 1360000 (:bitrate d1)))
      (is (= :hold (:action h2)))
      (is (= :ascend (:action a1)))
      (is (= 1600000 (:bitrate a1))))))

(deftest live-mf-encoder-dynamic-bitrate-test
  (testing "ICodecAPI::SetValue dynamically updates bitrate & forces IDR on CMSH264EncoderMFT"
    (with-open [arena (Arena/ofConfined)]
      (let [mf-ctx (mf/init-mf! arena)
            e      (enc/create-h264-encoder! mf-ctx 320 240 20 2000000)]
        (try
          (is (true? (enc/set-bitrate! e 1200000)))
          (is (true? (enc/set-bitrate! e 1600000)))
          (is (true? (enc/force-keyframe! e)))
          (finally
            (enc/destroy-h264-encoder! e)
            (mf/shutdown-mf! mf-ctx)))))))

(deftest async-gop-sender-and-throttle-proxy-test
  (testing "AsyncGopSender decouples writes, reports telemetry, and triggers on-need-keyframe! on overflow"
    (let [sent      (atom [])
          need-kf   (atom 0)
          fake-rtmp {:out (java.io.ByteArrayOutputStream.)}
          ;; Use with-redefs on send-tag! to simulate a slow TCP socket (40ms per frame)
          _ (with-redefs [srs.rtmp.client/send-tag!
                          (fn [_ pkt]
                            (Thread/sleep 40)
                            (swap! sent conj pkt)
                            (alength ^bytes (:payload pkt)))]
              (let [s (sender/start-async-sender!
                       fake-rtmp
                       {:max-frames 3
                        :max-bytes 1000000
                        :on-need-keyframe! #(swap! need-kf inc)})]
                (try
                  ;; Burst 1 keyframe + 5 P-frames faster than socket drains -> triggers Whole-GOP drop
                  (sender/enqueue! s {:message-type-id 9 :timestamp 0 :payload (byte-array 100) :keyframe? true :seq-hdr? false})
                  (dotimes [i 5]
                    (sender/enqueue! s {:message-type-id 9 :timestamp (* (inc i) 33) :payload (byte-array 100) :keyframe? false :seq-hdr? false}))
                  ;; Next keyframe resumes cleanly
                  (sender/enqueue! s {:message-type-id 9 :timestamp 200 :payload (byte-array 100) :keyframe? true :seq-hdr? false})
                  (Thread/sleep 200)
                  (let [tel (sender/telemetry s)]
                    (is (pos? (:dropped-gops tel)))
                    (is (pos? @need-kf))
                    (is (pos? (:sent-frames tel))))
                  (finally
                    (sender/stop! s)))))]
      (is (seq @sent))))
  (testing "Throttle proxy binds ephemeral port and updates bps cleanly"
    (let [p (proxy/start-proxy! 0 "127.0.0.1" 19350 2000000)]
      (try
        (is (pos? (:port p)))
        ((:set-bps! p) 400000)
        (is (= 400000 @(:bps-atom p)))
        (finally
          ((:stop! p)))))))

(deftest nrepl-live-abr-control-plane-test
  (testing "Multi-strategy ABR + live nREPL status, set-strategy!, tune!, and set-bitrate!"
    (let [dbr-atom (atom (dbr/create-controller {:strategy :hybrid :min-bitrate 400000 :max-bitrate 2000000}))]
      (pub-repl/attach! {:dbr-atom dbr-atom :async-tx nil :encoder nil :config {:url "rtmp://127.0.0.1:19350/live/test"}})
      (try
        (is (= :hybrid (:strategy (pub-repl/status))))
        (is (= 2000 (:target-kbps (pub-repl/status))))
        ;; Hot-swap to :aimd and step congestion -> 2000k * 0.65 = 1300k
        (is (= {:ok true :prev-strategy :hybrid :strategy :aimd} (pub-repl/set-strategy! :aimd)))
        (let [r (dbr/step @dbr-atom 0 {:congested? true})]
          (reset! dbr-atom (:state r))
          (is (= :descend (:action r)))
          (is (= 1300000 (:bitrate r))))
        ;; Hot-swap to :ladder -> cuts 2/3 (1300k / 3 = 433k)
        (pub-repl/set-strategy! :ladder)
        (let [r (dbr/step @dbr-atom 5000 {:congested? true})]
          (reset! dbr-atom (:state r))
          (is (= :descend (:action r)))
          (is (= 433333 (:bitrate r))))
        ;; Manual bitrate override & tune
        (is (= {:ok true :prev-kbps 433 :target-kbps 1100} (pub-repl/set-bitrate! 1100000)))
        (is (= 1100 (:target-kbps (pub-repl/status))))
        (is (true? (:ok (pub-repl/tune! {:descend-cooldown-ms 1500}))))
        (is (= 1500 (:descend-cooldown-ms (pub-repl/abr))))
        (finally
          (pub-repl/detach!))))))

(deftest gpu-zero-copy-dxgi-d3d11-nvenc-test
  (testing "Level 2 GPU-to-GPU Zero-Copy: D3D11 VRAM BGRA -> VideoProcessor NV12 -> MFCreateDXGISurfaceBuffer -> Hardware H.264 MFT (NVENC)"
    (with-open [arena (Arena/ofShared)]
      (let [mf-ctx   (mf/init-mf! arena)
            gpu-pipe (dxgi/create-gpu-pipeline! arena {:src-w 640 :src-h 360 :out-w 640 :out-h 360 :fps 30 :enable-dupl? false})
            hw       (hw-enc/create-hw-h264-encoder! mf-ctx (:device gpu-pipe) 640 360 30 2000000)]
        (try
          (let [aus (loop [i 0 acc []]
                      (if (>= i 15)
                        acc
                        (let [nv12-tex (dxgi/capture-gpu-nv12! gpu-pipe 0)
                              pkts     (hw-enc/encode-gpu-texture! hw nv12-tex (* i 33))]
                          (recur (inc i) (into acc pkts)))))
                flvs (mapv enc/annex-b->flv-avc aus)]
            (is (pos? (count aus)))
            (is (some :seq-hdr flvs))
            (is (some :keyframe? flvs))
            (is (true? (hw-enc/set-bitrate! hw 1200000)))
            (is (true? (hw-enc/force-keyframe! hw))))
          (finally
            (hw-enc/destroy-hw-h264-encoder! hw)
            (dxgi/destroy-gpu-pipeline! gpu-pipe)
            (mf/shutdown-mf! mf-ctx)))))))

(deftest direct-nvenc-api-zero-copy-test
  (testing "Direct nvEncodeAPI64.dll (P4 + ULTRA_LOW_LATENCY) GPU-to-GPU Zero-Copy H.264 + live nvEncReconfigureEncoder + Force-IDR"
    (with-open [arena (Arena/ofShared)]
      (let [gpu-pipe (dxgi/create-gpu-pipeline! arena {:src-w 640 :src-h 360 :out-w 640 :out-h 360 :fps 30 :enable-dupl? false})
            nv       (nvenc/create-nvenc-encoder! arena (:device gpu-pipe) (:nv12-tex gpu-pipe) 640 360 30 2000000)]
        (try
          (let [t0   (System/nanoTime)
                aus  (loop [i 0 acc []]
                       (if (>= i 10)
                         acc
                         (do
                           (when (= i 5)
                             (is (true? (nvenc/set-bitrate! nv 1000000)))
                             (is (true? (nvenc/force-keyframe! nv))))
                           (dxgi/capture-gpu-nv12! gpu-pipe 0)
                           (recur (inc i) (into acc (nvenc/encode-registered-frame! nv (* i 33)))))))
                ms   (/ (- (System/nanoTime) t0) 1e6)
                flvs (mapv enc/annex-b->flv-avc aus)]
            (println (format "[Direct NVENC] Encoded %d frames (Zero-Copy VRAM) in %.2f ms (%.2f ms/frame!)"
                             (count aus) ms (/ ms (max 1 (count aus)))))
            (is (= 10 (count aus)))
            (is (some :seq-hdr flvs))
            ;; Frame 0 (initial IDR) + Frame 5 (forced IDR) = at least 2 keyframes!
            (is (>= (count (filter :keyframe? flvs)) 2)))
          (finally
            (nvenc/destroy-nvenc-encoder! nv)
            (dxgi/destroy-gpu-pipeline! gpu-pipe)))))))
