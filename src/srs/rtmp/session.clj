(ns srs.rtmp.session
  "Per-connection RTMP session state machine running on a Java 21 Virtual Thread."
  (:require [srs.core.hub :as hub]
            [srs.http.hooks :as hooks]
            [srs.rtmp.amf0 :as amf0]
            [srs.rtmp.chunk :as chunk]
            [srs.rtmp.handshake :as handshake]
            [srs.rtmp.protocol :as proto])
  (:import [java.io BufferedInputStream BufferedOutputStream DataInputStream DataOutputStream EOFException IOException]
           [java.net Socket SocketException]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(set! *warn-on-reflection* true)

(defn- write-locked!
  [write-lock ^DataOutputStream out writer-state msg]
  (locking write-lock
    (chunk/write-message! out writer-state msg)))

(defn- normalize-metadata-packet
  "FFmpeg/OBS send ['@setDataFrame', 'onMetaData', {...}].
   Strip '@setDataFrame' so RTMP players receive ['onMetaData', {...}]."
  [msg]
  (try
    (let [vals (proto/decode-data msg)]
      (if (= "@setDataFrame" (first vals))
        (assoc msg
               :message-type-id proto/msg-data-amf0
               :csid proto/csid-data
               :payload (amf0/encode-all (rest vals)))
        msg))
    (catch Exception _
      msg)))

(defn- csid-for-message-type
  ^long [^long mtype]
  (case mtype
    8  proto/csid-audio
    9  proto/csid-video
    18 proto/csid-data
    proto/csid-command))

(defn- start-player-writer!
  [hub client-id stream-id ^LinkedBlockingQueue queue write-lock ^DataOutputStream out writer-state session-atom]
  (Thread/startVirtualThread
   (fn []
     (try
       (while (:running? @session-atom)
         (when-let [pkt (.poll queue 200 TimeUnit/MILLISECONDS)]
           (if (= :unpublish (:event pkt))
             (write-locked! write-lock out writer-state
                            (proto/on-status-msg stream-id "status"
                                                 "NetStream.Play.UnpublishNotify"
                                                 "Stream unpublished."))
             (let [out-msg {:csid              (csid-for-message-type (:message-type-id pkt))
                            :timestamp         (:timestamp pkt)
                            :message-type-id   (:message-type-id pkt)
                            :message-stream-id stream-id
                            :payload           (:payload pkt)}]
               (write-locked! write-lock out writer-state out-msg)
               (hub/update-client! hub client-id {:bytes-out @(:bytes-written writer-state)})))))
       (catch InterruptedException _ nil)
       (catch IOException _
         (swap! session-atom assoc :running? false))))))

(defn- stop-role!
  [hub client-id session-atom]
  (let [{:keys [role stream-key hook-ctx ^Thread player-thread]} @session-atom]
    (swap! session-atom assoc :role nil :stream-key nil :hook-ctx nil :player-thread nil)
    (when player-thread
      (.interrupt player-thread))
    (case role
      :publisher (do
                   (when stream-key (hub/publish-stop! hub stream-key client-id))
                   (when hook-ctx (hooks/invoke-hook-async! @(:hooks hub) :on-unpublish hook-ctx)))
      :player    (do
                   (when stream-key (hub/unsubscribe! hub stream-key client-id))
                   (when hook-ctx (hooks/invoke-hook-async! @(:hooks hub) :on-stop hook-ctx)))
      nil)))

(defn- handle-command!
  [hub config client-id write-lock out writer-state session-atom msg]
  (let [vals     (proto/decode-command msg)
        cmd-name (first vals)
        tx-id    (second vals)
        cmd-obj  (nth vals 2 nil)
        args     (drop 3 vals)]
    (case cmd-name
      "connect"
      (let [app          (get cmd-obj "app" "live")
            tc-url       (get cmd-obj "tcUrl")
            obj-enc      (get cmd-obj "objectEncoding" 0)
            fourcc-list  (get cmd-obj "fourCcList")
            chunk-size   (long (get config :chunk-size 4096))
            win-ack      (long (get config :window-ack-size 2500000))
            peer-bw      (long (get config :peer-bandwidth 2500000))]
        (swap! session-atom assoc :app app :tc-url tc-url :fourcc-list fourcc-list)
        (hub/update-client! hub client-id {:app app :tc-url tc-url :type "connected"})
        (write-locked! write-lock out writer-state (proto/window-ack-size-msg win-ack))
        (write-locked! write-lock out writer-state (proto/set-peer-bandwidth-msg peer-bw 2))
        (write-locked! write-lock out writer-state (proto/set-chunk-size-msg chunk-size))
        (chunk/set-chunk-size! writer-state chunk-size)
        (write-locked! write-lock out writer-state (proto/connect-result-msg tx-id obj-enc fourcc-list)))

      ("releaseStream" "FCPublish" "FCUnpublish" "_checkbw")
      (when (and (number? tx-id) (pos? (double tx-id)))
        (write-locked! write-lock out writer-state (proto/result-msg tx-id)))

      "createStream"
      (let [sid (long (:stream-id @session-atom))]
        (write-locked! write-lock out writer-state (proto/create-stream-result-msg tx-id sid)))

      "publish"
      (let [raw-name (first args)
            {:keys [app tc-url ip stream-id]} @session-atom
            sid      (long stream-id)
            sinfo    (hub/normalize-stream-key app raw-name)
            hook-ctx {:client-id client-id
                      :ip        ip
                      :app       (:app sinfo)
                      :stream    (:name sinfo)
                      :param     (hooks/extract-param raw-name)
                      :tc-url    tc-url}
            hook-res (hooks/invoke-hook! @(:hooks hub) :on-publish hook-ctx)]
        (if-not (:ok hook-res)
          (write-locked! write-lock out writer-state
                         (proto/on-status-msg sid "error" "NetStream.Publish.Unauthorized"
                                              (str "Publish rejected by webhook for " (:stream-key sinfo))))
          (let [res (hub/publish-start! hub sinfo client-id)]
            (if (:ok res)
              (do
                (swap! session-atom assoc :role :publisher :stream-key (:stream-key sinfo) :hook-ctx hook-ctx)
                (write-locked! write-lock out writer-state
                               (proto/user-control-msg proto/uc-stream-begin sid))
                (write-locked! write-lock out writer-state
                               (proto/on-status-msg sid "status" "NetStream.Publish.Start"
                                                    (str "Start publishing " (:stream-key sinfo)))))
              (write-locked! write-lock out writer-state
                             (proto/on-status-msg sid "error" "NetStream.Publish.BadName"
                                                  (str "Stream already publishing: " (:stream-key sinfo))))))))

      "play"
      (let [raw-name (first args)
            {:keys [app tc-url ip stream-id]} @session-atom
            sid      (long stream-id)
            sinfo    (hub/normalize-stream-key app raw-name)
            hook-ctx {:client-id client-id
                      :ip        ip
                      :app       (:app sinfo)
                      :stream    (:name sinfo)
                      :param     (hooks/extract-param raw-name)
                      :tc-url    tc-url}
            hook-res (hooks/invoke-hook! @(:hooks hub) :on-play hook-ctx)]
        (if-not (:ok hook-res)
          (write-locked! write-lock out writer-state
                         (proto/on-status-msg sid "error" "NetStream.Play.Unauthorized"
                                              (str "Play rejected by webhook for " (:stream-key sinfo))))
          (let [{:keys [queue]} (hub/subscribe! hub sinfo client-id)]
            (write-locked! write-lock out writer-state
                           (proto/user-control-msg proto/uc-stream-begin sid))
            (write-locked! write-lock out writer-state
                           (proto/on-status-msg sid "status" "NetStream.Play.Reset"
                                                (str "Playing and resetting " (:stream-key sinfo))))
            (write-locked! write-lock out writer-state
                           (proto/on-status-msg sid "status" "NetStream.Play.Start"
                                                (str "Started playing " (:stream-key sinfo))))
            (let [t (start-player-writer! hub client-id sid queue write-lock out writer-state session-atom)]
              (swap! session-atom assoc
                     :role :player
                     :stream-key (:stream-key sinfo)
                     :hook-ctx hook-ctx
                     :player-thread t)))))

      ("deleteStream" "closeStream")
      (stop-role! hub client-id session-atom)

      ;; Ignore unknown commands gracefully
      nil)))

(defn handle-stream!
  "Handle an RTMP 1.0 session over any bidirectional InputStream/OutputStream (TCP Socket OR QUIC QuicStream!)."
  [hub config remote-ip remote-port ^java.io.InputStream raw-in ^java.io.OutputStream raw-out close-fn!]
  (let [client-id    (hub/register-client! hub {:ip remote-ip :port remote-port})
        reader-state (chunk/create-reader-state)
        writer-state (chunk/create-writer-state)
        write-lock   (Object.)
        session-atom (atom {:app             "live"
                            :ip              remote-ip
                            :tc-url          nil
                            :stream-id       1
                            :role            nil
                            :stream-key      nil
                            :hook-ctx        nil
                            :peer-window-ack 2500000
                            :last-ack-sent   0
                            :player-thread   nil
                            :running?        true})]
    (try
      (let [in  (DataInputStream. (BufferedInputStream. raw-in 65536))
            out (DataOutputStream. (BufferedOutputStream. raw-out 65536))]
        (handshake/server-handshake! in out)
        (loop []
          (when (:running? @session-atom)
            (when-let [msg (chunk/read-message in reader-state)]
              ;; Update received byte counters & send RTMP Ack when window threshold reached
              (let [bytes-in ^long @(:bytes-read reader-state)
                    {:keys [peer-window-ack last-ack-sent]} @session-atom]
                (hub/update-client! hub client-id {:bytes-in  bytes-in
                                                   :bytes-out @(:bytes-written writer-state)})
                (when (and (pos? ^long peer-window-ack)
                           (>= (- bytes-in ^long last-ack-sent) ^long peer-window-ack))
                  (swap! session-atom assoc :last-ack-sent bytes-in)
                  (write-locked! write-lock out writer-state (proto/ack-msg bytes-in))))

              ;; Dispatch by RTMP message type
              (let [mtype (long (:message-type-id msg))
                    ^bytes payload (:payload msg)]
                (cond
                  (= mtype proto/msg-set-chunk-size)
                  (when (>= (alength payload) 4)
                    (chunk/set-chunk-size! reader-state (proto/read-u32-be payload 0)))

                  (= mtype proto/msg-window-ack-size)
                  (when (>= (alength payload) 4)
                    (swap! session-atom assoc :peer-window-ack (proto/read-u32-be payload 0)))

                  (or (= mtype proto/msg-command-amf0)
                      (= mtype proto/msg-command-amf3))
                  (handle-command! hub config client-id write-lock out writer-state session-atom msg)

                  (or (= mtype proto/msg-data-amf0)
                      (= mtype proto/msg-data-amf3))
                  (when (= :publisher (:role @session-atom))
                    (hub/broadcast! hub (:stream-key @session-atom)
                                    (normalize-metadata-packet msg)))

                  (or (= mtype proto/msg-audio)
                      (= mtype proto/msg-video))
                  (when (= :publisher (:role @session-atom))
                    (hub/broadcast! hub (:stream-key @session-atom) msg))

                  :else nil))
              (recur)))))
      (catch EOFException _ nil)
      (catch SocketException _ nil)
      (catch IOException _ nil)
      (catch Exception e
        (binding [*out* *err*]
          (println (str "[rtmp-session " client-id "] error: " (.getMessage e)))))
      (finally
        (swap! session-atom assoc :running? false)
        (stop-role! hub client-id session-atom)
        (hub/unregister-client! hub client-id)
        (when close-fn! (try (close-fn!) (catch Exception _ nil)))))))

(defn handle-connection!
  "Handle a single accepted RTMP TCP client socket lifecycle."
  [hub config ^Socket socket]
  (try (.setTcpNoDelay socket true) (catch Exception _ nil))
  (handle-stream! hub config
                  (.getHostAddress (.getInetAddress socket))
                  (.getPort socket)
                  (.getInputStream socket)
                  (.getOutputStream socket)
                  #(.close socket)))
