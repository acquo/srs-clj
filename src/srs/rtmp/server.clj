(ns srs.rtmp.server
  "RTMP TCP server using Java 21 Virtual Threads (mirroring SRS State Threads model)."
  (:require [srs.rtmp.session :as session])
  (:import [java.net InetAddress ServerSocket SocketException]
           [java.util.concurrent ExecutorService Executors]))

(set! *warn-on-reflection* true)

(defn start-server!
  "Start the RTMP TCP server. Pass :rtmp-port 0 for an ephemeral OS-assigned port.
   Returns a server handle map with :port, :socket, :stop!."
  [hub config]
  (let [host      (or (:rtmp-host config) "0.0.0.0")
        port      (int (or (:rtmp-port config) 1935))
        addr      (InetAddress/getByName host)
        server    (ServerSocket. port 128 addr)
        actual-port (.getLocalPort server)
        executor  ^ExecutorService (Executors/newVirtualThreadPerTaskExecutor)
        running?  (atom true)
        accept-thread
        (Thread/startVirtualThread
         (fn []
           (while @running?
             (try
               (let [socket (.accept server)]
                 (.submit executor
                          ^Runnable (fn []
                                      (session/handle-connection! hub config socket))))
               (catch SocketException _
                 (reset! running? false))
               (catch Exception e
                 (when @running?
                   (binding [*out* *err*]
                     (println "[rtmp-server] accept error:" (.getMessage e)))))))))]
    {:host          host
     :port          actual-port
     :socket        server
     :executor      executor
     :accept-thread accept-thread
     :stop!         (fn []
                      (reset! running? false)
                      (try (.close server) (catch Exception _ nil))
                      (.shutdownNow executor))}))
