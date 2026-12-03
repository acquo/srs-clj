(ns srs.gaming.ws-server
  "100% Pure JVM RFC 6455 Binary WebSocket Server for Moonlight-style Cloud Gaming Input & Control.
   Runs on Java 21 Virtual Threads with TCP_NODELAY=true for sub-millisecond LAN input latency.
   Zero external dependencies!"
  (:require [clojure.string :as str]
            [srs.gaming.protocol :as gp])
  (:import [java.io BufferedInputStream DataInputStream InputStream OutputStream]
           [java.net InetSocketAddress ServerSocket Socket]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util Base64]))

(set! *warn-on-reflection* true)

(def ^:private ws-guid "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")

(defn- ws-accept-key ^String [^String key]
  (let [md (MessageDigest/getInstance "SHA-1")
        h  (.digest md (.getBytes (str (str/trim key) ws-guid) StandardCharsets/UTF_8))]
    (.encodeToString (Base64/getEncoder) h)))

(defn- read-http-headers
  "Read HTTP upgrade request headers until CRLFCRLF. Returns header map (lowercased keys) or nil."
  [^InputStream in]
  (let [sb (StringBuilder.)]
    (loop [prev3 0 prev2 0 prev1 0]
      (let [b (.read in)]
        (cond
          (neg? b) nil
          (and (= prev3 13) (= prev2 10) (= prev1 13) (= b 10))
          (let [lines (str/split (.toString sb) #"\r\n")]
            (into {}
                  (for [line (rest lines)
                        :let [idx (str/index-of line ":")]
                        :when idx]
                    [(str/lower-case (str/trim (subs line 0 idx)))
                     (str/trim (subs line (inc idx)))])))
          :else
          (do
            (.append sb (char b))
            (when (< (.length sb) 8192)
              (recur prev2 prev1 b))))))))

(defn- write-ws-frame!
  "Write an unmasked server-to-client RFC 6455 WebSocket frame."
  [^OutputStream out ^long opcode ^bytes payload]
  (let [len (alength payload)]
    (locking out
      (.write out (int (bit-or 0x80 (bit-and opcode 0x0F))))
      (cond
        (< len 126)
        (.write out (int len))

        (< len 65536)
        (do
          (.write out 126)
          (.write out (int (bit-and (unsigned-bit-shift-right len 8) 0xFF)))
          (.write out (int (bit-and len 0xFF))))

        :else
        (do
          (.write out 127)
          (dotimes [i 8]
            (.write out (int (bit-and (unsigned-bit-shift-right (long len) (* (- 7 i) 8)) 0xFF))))))
      (when (pos? len)
        (.write out payload))
      (.flush out))))

(defn- read-ws-frame
  "Read one RFC 6455 WebSocket frame. Returns {:opcode int :payload byte[]} or nil on EOF."
  [^DataInputStream din]
  (let [b0 (.read din)]
    (when-not (neg? b0)
      (let [b1     (.read din)]
        (when-not (neg? b1)
          (let [opcode  (bit-and b0 0x0F)
                masked? (not (zero? (bit-and b1 0x80)))
                len0    (bit-and b1 0x7F)
                plen    (cond
                          (< len0 126) len0
                          (= len0 126) (.readUnsignedShort din)
                          :else        (long (.readLong din)))]
            (when (<= plen 65536)
              (let [mask    (when masked?
                              (let [m (byte-array 4)]
                                (.readFully din m)
                                m))
                    payload (byte-array (int plen))]
                (when (pos? plen)
                  (.readFully din payload)
                  (when masked?
                    (let [^bytes m mask]
                      (dotimes [i (int plen)]
                        (aset payload i
                              (unchecked-byte (bit-xor (aget payload i)
                                                       (aget m (bit-and i 3)))))))))
                {:opcode opcode :payload payload}))))))))

(defn- handle-client!
  [^Socket sock {:keys [on-input on-idr on-bitrate]} stats running?]
  (try
    (.setTcpNoDelay sock true)
    (let [in  (BufferedInputStream. (.getInputStream sock) 4096)
          out (.getOutputStream sock)
          hdr (read-http-headers in)
          key (get hdr "sec-websocket-key")]
      (if-not key
        (.close sock)
        (let [resp (str "HTTP/1.1 101 Switching Protocols\r\n"
                        "Upgrade: websocket\r\n"
                        "Connection: Upgrade\r\n"
                        "Sec-WebSocket-Accept: " (ws-accept-key key) "\r\n\r\n")]
          (.write out (.getBytes resp StandardCharsets/US_ASCII))
          (.flush out)
          (swap! stats update :clients inc)
          (let [din (DataInputStream. in)]
            (try
              (while (and @running? (not (.isClosed sock)))
                (if-let [{:keys [opcode payload]} (read-ws-frame din)]
                  (case (int opcode)
                    2 ;; Binary frame (Moonlight-style protocol)
                    (when-let [ev (gp/decode-packet payload)]
                      (swap! stats update :packets inc)
                      (case (:type ev)
                        :ping
                        (do
                          (swap! stats update :pings inc)
                          (write-ws-frame! out 2 (gp/encode-packet {:type :pong :ts (:ts ev)})))

                        :idr-request
                        (do
                          (swap! stats update :idr-requests inc)
                          (when on-idr (on-idr)))

                        :set-bitrate
                        (do
                          (swap! stats update :bitrate-changes inc)
                          (when on-bitrate (on-bitrate (:kbps ev))))

                        ;; Input events: mouse / keyboard
                        (when on-input (on-input ev))))

                    9 ;; WebSocket Ping -> Pong
                    (write-ws-frame! out 10 payload)

                    8 ;; Close
                    (do
                      (try (write-ws-frame! out 8 (byte-array 0)) (catch Exception _ nil))
                      (.close sock))

                    nil)
                  (.close sock)))
              (finally
                (swap! stats update :clients dec)))))))
    (catch Exception _ nil)
    (finally
      (try (.close sock) (catch Exception _ nil)))))

(defn start-server!
  "Start the pure-JVM Cloud Gaming binary WebSocket server on `port` (0 = ephemeral).
   `callbacks`: {:on-input fn :on-idr fn :on-bitrate fn}
   Returns {:port int :stop! fn :stats atom}."
  [port callbacks]
  (let [srv      (ServerSocket.)
        _        (.setReuseAddress srv true)
        _        (.bind srv (InetSocketAddress. "0.0.0.0" (int port)))
        actual-p (.getLocalPort srv)
        running? (atom true)
        stats    (atom {:clients 0 :packets 0 :pings 0 :idr-requests 0 :bitrate-changes 0})
        accept-t (.start (Thread/ofVirtual)
                         (reify Runnable
                           (run [_]
                             (while @running?
                               (try
                                 (let [sock (.accept srv)]
                                   (.start (Thread/ofVirtual)
                                           (reify Runnable
                                             (run [_]
                                               (handle-client! sock callbacks stats running?)))))
                                 (catch Exception _ nil))))))]
    {:port   actual-p
     :stats  stats
     :thread accept-t
     :stop!  (fn []
               (reset! running? false)
               (try (.close srv) (catch Exception _ nil)))}))
