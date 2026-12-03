(ns srs.gaming.gaming-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.gaming.protocol :as gp]
            [srs.gaming.win-input :as win-input]
            [srs.gaming.ws-server :as ws-srv]
            [srs.player.win32 :as w])
  (:import [java.lang.foreign Arena MemorySegment]
           [java.net URI]
           [java.net.http HttpClient WebSocket WebSocket$Listener]
           [java.nio ByteBuffer]
           [java.util.concurrent CompletableFuture TimeUnit]))

(deftest protocol-roundtrip-test
  (testing "All Moonlight-style binary packets round-trip cleanly"
    (doseq [ev [{:type :mouse-rel :dx -42 :dy 137}
                {:type :mouse-abs :x 32768 :y 65535}
                {:type :mouse-button :button 1 :down? true}
                {:type :mouse-button :button 3 :down? false}
                {:type :mouse-scroll :delta -120}
                {:type :key :scancode 0x11 :down? true :extended? false}
                {:type :key :scancode 0x48 :down? false :extended? true}
                {:type :ping :ts 1700000123456}
                {:type :pong :ts 1700000123456}
                {:type :idr-request}
                {:type :set-bitrate :kbps 8000}]]
      (let [bs (gp/encode-packet ev)]
        (is (= ev (gp/decode-packet bs)))))
    (is (nil? (gp/decode-packet (byte-array [0x00 0x01 0x00 0x00 0x00 0x00]))))))

(deftest win-input-struct-layout-test
  (testing "Windows x64 INPUT (40B) FFM memory layout for Mouse and ScanCode Keyboard"
    (with-open [arena (Arena/ofShared)]
      (let [inj (win-input/create-injector arena {:dry-run? true})
            ^MemorySegment buf (:buf inj)]
        (is (= 1 (win-input/inject-event! inj {:type :mouse-rel :dx 15 :dy -9})))
        (is (= 0 (.get buf w/C_INT 0)))    ;; INPUT_MOUSE
        (is (= 15 (.get buf w/C_INT 8)))   ;; dx
        (is (= -9 (.get buf w/C_INT 12)))  ;; dy
        (is (= win-input/mouseeventf-move (.get buf w/C_INT 20)))

        (is (= 1 (win-input/inject-event! inj {:type :mouse-abs :x 1000 :y 2000})))
        (is (= (bit-or win-input/mouseeventf-move win-input/mouseeventf-absolute)
               (.get buf w/C_INT 20)))

        (is (= 1 (win-input/inject-event! inj {:type :key :scancode 0x48 :down? true :extended? true})))
        (is (= 1 (.get buf w/C_INT 0)))      ;; INPUT_KEYBOARD
        (is (= 0 (.get buf w/C_SHORT 8)))    ;; wVk = 0
        (is (= 0x48 (.get buf w/C_SHORT 10))) ;; wScan = ArrowUp
        (is (= (bit-or win-input/keyeventf-scancode win-input/keyeventf-extendedkey)
               (.get buf w/C_INT 12)))
        (is (= {:mouse-rel 1 :mouse-abs 1 :mouse-btn 0 :mouse-scroll 0 :key 1}
               @(:stats inj)))))))

(deftest ws-server-end-to-end-test
  (testing "Pure-JVM RFC 6455 Binary WebSocket Server: PING/PONG RTT + Input + Force-IDR + Bitrate"
    (with-open [arena (Arena/ofShared)]
      (let [inj      (win-input/create-injector arena {:dry-run? true})
            received (atom [])
            idrs     (atom 0)
            bitrates (atom [])
            srv      (ws-srv/start-server!
                      0
                      {:on-input   (fn [ev]
                                     (win-input/inject-event! inj ev)
                                     (swap! received conj ev))
                       :on-idr     (fn [] (swap! idrs inc))
                       :on-bitrate (fn [kbps] (swap! bitrates conj kbps))})
            pong-fut (CompletableFuture.)]
        (try
          (let [client (HttpClient/newHttpClient)
                ^WebSocket ws
                (.get (.buildAsync
                       (.newWebSocketBuilder client)
                       (URI/create (str "ws://127.0.0.1:" (:port srv) "/gaming"))
                       (reify WebSocket$Listener
                         (onBinary [_ ws data _last]
                           (let [bs (byte-array (.remaining data))]
                             (.get data bs)
                             (.complete pong-fut (gp/decode-packet bs)))
                           (.request ws 1)
                           nil)))
                      5 TimeUnit/SECONDS)]
            (try
              ;; 1. PING -> PONG roundtrip
              (.get (.sendBinary ws (ByteBuffer/wrap (gp/encode-packet {:type :ping :ts 987654321})) true) 5 TimeUnit/SECONDS)
              (let [pong (.get pong-fut 5 TimeUnit/SECONDS)]
                (is (= {:type :pong :ts 987654321} pong)))
              ;; 2. Mouse rel + Key W + Force-IDR + Live Bitrate
              (doseq [ev [{:type :mouse-rel :dx 12 :dy -8}
                          {:type :key :scancode 0x11 :down? true :extended? false}
                          {:type :idr-request}
                          {:type :set-bitrate :kbps 4000}]]
                (.get (.sendBinary ws (ByteBuffer/wrap (gp/encode-packet ev)) true) 5 TimeUnit/SECONDS))
              ;; Wait briefly for server virtual thread to process all 4 frames
              (loop [i 0]
                (when (and (< i 50) (or (< (count @received) 2) (zero? @idrs) (empty? @bitrates)))
                  (Thread/sleep 20)
                  (recur (inc i))))
              (is (= [{:type :mouse-rel :dx 12 :dy -8}
                      {:type :key :scancode 0x11 :down? true :extended? false}]
                     @received))
              (is (= 1 @idrs))
              (is (= [4000] @bitrates))
              (is (= 1 (:mouse-rel @(:stats inj))))
              (is (= 1 (:key @(:stats inj))))
              (finally
                (.sendClose ws WebSocket/NORMAL_CLOSURE "done"))))
          (finally
            ((:stop! srv))))))))
