(ns srs.rtc.rtc-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [srs.config :as config]
            [srs.core.hub :as hub]
            [srs.hls.ts-muxer :as ts-mux]
            [srs.rtc.dtls :as dtls]
            [srs.rtc.rtp-h264 :as rtp-h264]
            [srs.rtc.sdp :as sdp]
            [srs.rtc.server :as rtc-server]
            [srs.rtc.srtp :as srtp]
            [srs.rtc.stun :as stun])
  (:import [java.net DatagramPacket DatagramSocket InetAddress]
           [java.nio ByteBuffer ByteOrder]
           [java.util Arrays]))

(deftest stun-binding-codec-test
  (testing "Parse STUN Binding Request and build authenticated Binding Response"
    (let [txn   (byte-array [1 2 3 4 5 6 7 8 9 10 11 12])
          uname (.getBytes "srvUfrag:cliUfrag" "UTF-8")
          pad-n (* 4 (quot (+ (alength uname) 3) 4))
          req   (byte-array (+ 20 4 pad-n))
          bb    (doto (ByteBuffer/wrap req) (.order ByteOrder/BIG_ENDIAN))]
      (.putShort bb (short stun/msg-binding-request))
      (.putShort bb (short (+ 4 pad-n)))
      (.putInt bb stun/magic-cookie)
      (.put bb txn)
      (.putShort bb (short stun/attr-username))
      (.putShort bb (short (alength uname)))
      (.put bb uname)
      (is (true? (stun/stun-packet? req (alength req))))
      (let [parsed (stun/parse-stun req (alength req))
            resp   (stun/build-binding-response (:txn-id parsed)
                                                (InetAddress/getByName "127.0.0.1")
                                                54321
                                                "supersecreticepwd123456")]
        (is (= stun/msg-binding-request (:msg-type parsed)))
        (is (= "srvUfrag:cliUfrag" (:username parsed)))
        (is (= 64 (alength resp)))
        (is (= stun/msg-binding-response (:msg-type (stun/parse-stun resp (alength resp)))))))))

(deftest srtp-aes128-cm-hmac-sha1-roundtrip-test
  (testing "SRTP protect-rtp and unprotect-rtp round-trip and tamper rejection"
    (let [mkey   (byte-array (range 16))
          msalt  (byte-array (range 14))
          enc-c  (srtp/create-context mkey msalt)
          dec-c  (srtp/create-context mkey msalt)
          rtp    (byte-array 40)]
      (aset-byte rtp 0 (unchecked-byte 0x80))
      (aset-byte rtp 1 (unchecked-byte 0xE0))
      (aset-byte rtp 3 (byte 42))
      (aset-byte rtp 11 (byte 7))
      (dotimes [i 28] (aset-byte rtp (+ 12 i) (unchecked-byte (+ 100 i))))
      (let [protected (srtp/protect-rtp enc-c rtp)
            recovered (srtp/unprotect-rtp dec-c protected (alength protected))]
        (is (= (+ 40 srtp/auth-tag-len) (alength protected)))
        (is (some? recovered))
        (is (Arrays/equals rtp recovered))
        ;; Tampering with ciphertext must fail HMAC-SHA1-80 verification
        (aset-byte protected 20 (unchecked-byte (bit-xor (aget protected 20) 0xFF)))
        (is (nil? (srtp/unprotect-rtp (srtp/create-context mkey msalt) protected (alength protected))))))))

(deftest rtp-h264-fua-roundtrip-test
  (testing "RFC 6184 H.264 FU-A packetize (large IDR) -> depacketize back to FLV AVC"
    (let [avcc   (byte-array [0x17 0x00 0 0 0
                              0x01 0x42 0x00 0x1F 0xFF
                              0xE1 0x00 0x04 0x67 0x42 0x00 0x1F
                              0x01 0x00 0x04 0x68 0xCE 0x3C 0x80])
          cfg    (ts-mux/parse-avc-config avcc)
          ;; 2500-byte IDR NALU -> triggers FU-A fragmentation (> 1180 bytes)
          idr-sz 2500
          flv    (byte-array (+ 5 4 idr-sz))
          _      (do (aset-byte flv 0 (byte 0x17))
                     (aset-byte flv 1 (byte 0x01))
                     (aset-byte flv 7 (unchecked-byte (bit-and (unsigned-bit-shift-right idr-sz 8) 0xFF)))
                     (aset-byte flv 8 (unchecked-byte (bit-and idr-sz 0xFF)))
                     (aset-byte flv 9 (byte 0x65)))
          rtps   (rtp-h264/packetize-avc-frame! {:pt 96 :ssrc 0x12345678 :seq-atom (atom 1)} cfg flv 100 true)
          depack (rtp-h264/create-depacketizer)
          out    (vec (mapcat #(rtp-h264/depacketize-rtp! depack %) rtps))]
      ;; SPS + PPS + 3 FU-A fragments = 5 RTP packets
      (is (>= (count rtps) 5))
      ;; Reassembled back into 1 AVC seq header + 1 IDR FLV frame!
      (is (= 2 (count out)))
      (is (= 0 (aget ^bytes (:payload (first out)) 1)))
      (is (= 1 (aget ^bytes (:payload (second out)) 1))))))

(deftest webrtc-sdp-cert-and-live-stun-test
  (testing "Generate ECDSA P-256 cert, create WHEP session, and pass live UDP STUN binding check"
    (let [h    (hub/create-hub (assoc config/default-config :hls-enabled? false))
          srv  (rtc-server/start-rtc-server! h {:rtc-port 0 :rtc-candidate-ip "127.0.0.1"})]
      (try
        (let [offer  (str "v=0\r\n"
                          "a=ice-ufrag:cli12345\r\n"
                          "a=ice-pwd:clientpassword1234567890\r\n"
                          "m=video 9 UDP/TLS/RTP/SAVPF 102 96\r\n"
                          "a=mid:0\r\n"
                          "a=rtpmap:102 H264/90000\r\n"
                          "a=fmtp:102 level-asymmetry-allowed=1;packetization-mode=1;profile-level-id=42e01f\r\n")
              res    (rtc-server/create-session! srv {:mode :play :app "live" :stream "demo" :offer-sdp offer})
              answer (:answer-sdp res)]
          (is (str/includes? answer "a=ice-lite"))
          (is (str/includes? answer "a=setup:passive"))
          (is (str/includes? answer "a=rtpmap:102 H264/90000"))
          (is (str/includes? answer "a=fingerprint:sha-256 "))
          ;; Live UDP STUN Binding Request against our running WebRTC UDP port!
          (with-open [csock (DatagramSocket.)]
            (.setSoTimeout csock 2000)
            (let [uname (.getBytes (str (:ice-ufrag res) ":cli12345") "UTF-8")
                  pad-n (* 4 (quot (+ (alength uname) 3) 4))
                  req   (byte-array (+ 20 4 pad-n))
                  bb    (doto (ByteBuffer/wrap req) (.order ByteOrder/BIG_ENDIAN))
                  _     (do (.putShort bb (short stun/msg-binding-request))
                            (.putShort bb (short (+ 4 pad-n)))
                            (.putInt bb stun/magic-cookie)
                            (.put bb (byte-array [9 8 7 6 5 4 3 2 1 0 1 2]))
                            (.putShort bb (short stun/attr-username))
                            (.putShort bb (short (alength uname)))
                            (.put bb uname))
                  _     (.send csock (DatagramPacket. req (alength req) (InetAddress/getByName "127.0.0.1") (int (:port srv))))
                  rbuf  (byte-array 256)
                  rdp   (DatagramPacket. rbuf (alength rbuf))
                  _     (.receive csock rdp)
                  resp  (stun/parse-stun (.getData rdp) (.getLength rdp))]
              (is (= stun/msg-binding-response (:msg-type resp))))))
        (finally
          ((:stop! srv)))))))
