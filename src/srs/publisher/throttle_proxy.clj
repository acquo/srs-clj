(ns srs.publisher.throttle-proxy
  "Programmable TCP bandwidth throttling proxy for live DBR & Whole-GOP Drop verification.
   Forwards TCP traffic (e.g. RTMP publish) with a dynamically adjustable bytes/sec token bucket."
  (:import [java.io InputStream OutputStream]
           [java.net InetAddress ServerSocket Socket SocketException]))

(set! *warn-on-reflection* true)

(defn- pipe-throttled!
  [^InputStream in ^OutputStream out bps-atom running?]
  (let [buf (byte-array 4096)]
    (try
      (loop [tokens  4096.0
             last-ns (System/nanoTime)]
        (when @running?
          (let [n (.read in buf)]
            (when (pos? n)
              (let [rate-bps (double @bps-atom)
                    rate-Bps (/ rate-bps 8.0)
                    now-ns   (System/nanoTime)
                    dt-s     (/ (- now-ns last-ns) 1e9)
                    avail    (min (* rate-Bps 0.25) (+ tokens (* rate-Bps dt-s)))
                    need     (- (double n) avail)]
                (when (pos? need)
                  (let [sleep-ms (long (Math/ceil (* 1000.0 (/ need rate-Bps))))]
                    (when (pos? sleep-ms)
                      (Thread/sleep sleep-ms))))
                (.write out buf 0 n)
                (.flush out)
                (recur (max 0.0 (- avail (double n))) (System/nanoTime)))))))
      (catch Exception _ nil))))

(defn- pipe-direct!
  [^InputStream in ^OutputStream out running?]
  (let [buf (byte-array 8192)]
    (try
      (while @running?
        (let [n (.read in buf)]
          (if (pos? n)
            (do (.write out buf 0 n) (.flush out))
            (reset! running? false))))
      (catch Exception _ nil))))

(defn start-proxy!
  "Start a TCP throttling proxy on `listen-port` (0 = ephemeral) forwarding to `target-host:target-port`.
   `initial-bps` sets initial upstream bandwidth cap (bits/sec). Returns {:port :bps-atom :set-bps! :stop!}."
  [listen-port ^String target-host target-port initial-bps]
  (let [server   (ServerSocket. (int listen-port) 16 (InetAddress/getByName "127.0.0.1"))
        port     (.getLocalPort server)
        bps-atom (atom (long initial-bps))
        running? (atom true)]
    (Thread/startVirtualThread
     (fn []
       (while @running?
         (try
           (let [client   (.accept server)
                 upstream (Socket. target-host (int target-port))
                 conn-run (atom true)]
             ;; Small socket buffers so TCP backpressure propagates quickly during throttle tests!
             (.setReceiveBufferSize client 16384)
             (.setSendBufferSize upstream 16384)
             (Thread/startVirtualThread
              (fn []
                (try
                  (pipe-throttled! (.getInputStream client) (.getOutputStream upstream) bps-atom conn-run)
                  (finally
                    (reset! conn-run false)
                    (try (.close client) (catch Exception _ nil))
                    (try (.close upstream) (catch Exception _ nil))))))
             (Thread/startVirtualThread
              (fn []
                (try
                  (pipe-direct! (.getInputStream upstream) (.getOutputStream client) conn-run)
                  (finally
                    (reset! conn-run false)
                    (try (.close client) (catch Exception _ nil))
                    (try (.close upstream) (catch Exception _ nil)))))))
           (catch SocketException _ (reset! running? false))
           (catch Exception _ nil)))))
    {:port     port
     :bps-atom bps-atom
     :set-bps! (fn [new-bps] (reset! bps-atom (long new-bps)))
     :stop!    (fn []
                 (reset! running? false)
                 (try (.close server) (catch Exception _ nil)))}))
