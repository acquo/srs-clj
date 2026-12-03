(ns srs.publisher.sender
  "Production decoupled asynchronous RTMP sender with Whole-GOP Drop & live congestion telemetry.
   Decouples the encoder thread from blocking TCP socket writes, guarantees 0 orphaned P-frames
   on congestion, and triggers on-need-keyframe! callbacks so recovery is instantaneous."
  (:require [srs.moq.client :as moq-client]
            [srs.publisher.gop-dropper :as dropper]
            [srs.rtmp.client :as rtmp]
            [srs.srt.client :as srt-client]))

(set! *warn-on-reflection* true)

(defn start-async-sender!
  "Start a decoupled Virtual-Thread RTMP sender backed by a Whole-GOP Drop queue.
   Options:
     :max-frames          Max queued frames before Whole-GOP drop (default 45)
     :max-bytes           Max queued bytes before Whole-GOP drop (default 1.5 MB)
     :congestion-queue-ms Queue backlog age (ms) considered congested (default 350)
     :congestion-send-ms  Single-write TCP block (ms) considered congested (default 120)
     :on-need-keyframe!   Optional 0-arg callback invoked when a Whole-GOP drop enters awaiting-keyframe"
  [rtmp-client {:keys [max-frames max-bytes congestion-queue-ms congestion-send-ms on-need-keyframe!]
                :or   {max-frames          45
                       max-bytes           (* 1536 1024)
                       congestion-queue-ms 350
                       congestion-send-ms  120}}]
  (let [lock       (Object.)
        q-atom     (atom (dropper/create-queue {:max-frames max-frames :max-bytes max-bytes}))
        running?   (atom true)
        stats-atom (atom {:sent-frames       0
                          :sent-bytes        0
                          :last-send-ms      0
                          :max-send-ms       0
                          :window-start-ms   (System/currentTimeMillis)
                          :window-bytes      0
                          :tx-kbps           0
                          :last-dropped-gops 0
                          :error             nil})
        worker
        (Thread/startVirtualThread
         (fn []
           (try
             (while (or @running? (seq (:frames @q-atom)))
               (let [pkt (locking lock
                           (let [[p nq] (dropper/dequeue @q-atom)]
                             (if p
                               (do (reset! q-atom nq) p)
                               (do
                                 (when @running?
                                   (.wait lock 50))
                                 nil))))]
                 (when pkt
                   (let [t0   (System/nanoTime)
                         n    (long (case (:protocol rtmp-client)
                                      :srt (srt-client/send-tag! rtmp-client pkt)
                                      :moq (moq-client/send-tag! rtmp-client pkt)
                                      (rtmp/send-tag! rtmp-client pkt)))
                         dur  (quot (- (System/nanoTime) t0) 1000000)
                         now  (System/currentTimeMillis)]
                     (swap! stats-atom
                            (fn [st]
                              (let [w-bytes (+ (long (:window-bytes st)) n)
                                    w-dur   (- now (long (:window-start-ms st)))
                                    roll?   (>= w-dur 1000)]
                                (cond-> (-> st
                                            (update :sent-frames inc)
                                            (update :sent-bytes + n)
                                            (assoc :last-send-ms dur
                                                   :max-send-ms (max (long (:max-send-ms st)) dur)))
                                  roll?       (assoc :tx-kbps (quot (* w-bytes 8) (max 1 w-dur))
                                                     :window-bytes 0
                                                     :window-start-ms now)
                                  (not roll?) (assoc :window-bytes w-bytes)))))))))
             (catch InterruptedException _ nil)
             (catch Exception e
               (when @running?
                 (swap! stats-atom assoc :error (.getMessage e))
                 (reset! running? false))))))]
    {:lock                lock
     :client              rtmp-client
     :q-atom              q-atom
     :stats-atom          stats-atom
     :running?            running?
     :worker              worker
     :congestion-queue-ms (long congestion-queue-ms)
     :congestion-send-ms  (long congestion-send-ms)
     :on-need-keyframe!   on-need-keyframe!}))

(defn enqueue!
  "Non-blocking enqueue of an RTMP packet {:message-type-id :timestamp :payload :keyframe? :seq-hdr?}.
   Performs Whole-GOP drop if full, and triggers :on-need-keyframe! if awaiting a fresh IDR."
  [{:keys [lock q-atom on-need-keyframe!]} pkt]
  (let [pkt-with-enq (assoc pkt :enqueued-ms (System/currentTimeMillis))
        need-kf?
        (locking lock
          (let [before @q-atom
                after  (dropper/enqueue before pkt-with-enq)]
            (reset! q-atom after)
            (.notify lock)
            (and (not (:awaiting-keyframe? before))
                 (:awaiting-keyframe? after))))]
    (when (and need-kf? on-need-keyframe!)
      (on-need-keyframe!))))

(defn telemetry
  "Return live congestion & throughput snapshot for DBR decisions and logging."
  [{:keys [client q-atom stats-atom congestion-queue-ms congestion-send-ms]}]
  (let [q          @q-atom
        st         @stats-atom
        now        (System/currentTimeMillis)
        oldest     (first (:frames q))
        q-age-ms   (if-let [ems (get-in oldest [:pkt :enqueued-ms])]
                     (max 0 (- now (long ems)))
                     0)
        new-drops? (> (long (:dropped-gops q)) (long (:last-dropped-gops st)))
        _          (when new-drops?
                     (swap! stats-atom assoc :last-dropped-gops (:dropped-gops q)))
        srt-tel    (when (= :srt (:protocol client))
                     (srt-client/telemetry client))
        congested? (or new-drops?
                       (:congested? srt-tel)
                       (>= q-age-ms (long congestion-queue-ms))
                       (>= (long (:last-send-ms st)) (long congestion-send-ms)))]
    (cond-> {:queue-frames   (count (:frames q))
             :queue-bytes    (:total-bytes q)
             :queue-age-ms   q-age-ms
             :dropped-gops   (:dropped-gops q)
             :dropped-frames (:dropped-frames q)
             :sent-frames    (:sent-frames st)
             :sent-bytes     (:sent-bytes st)
             :last-send-ms   (:last-send-ms st)
             :tx-kbps        (:tx-kbps st)
             :congested?     congested?
             :error          (:error st)}
      srt-tel (assoc :srt-rtt-ms (:rtt-ms srt-tel)
                     :srt-naks   (:nak-count srt-tel)
                     :srt-rexmit (:retransmits srt-tel)))))

(defn stop!
  "Drain remaining packets briefly and shut down the async sender thread cleanly."
  [{:keys [lock running? ^Thread worker]}]
  (reset! running? false)
  (locking lock
    (.notifyAll lock))
  (try
    (.join worker 1500)
    (when (.isAlive worker)
      (.interrupt worker))
    (catch Exception _ nil)))
