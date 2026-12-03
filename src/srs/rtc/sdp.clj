(ns srs.rtc.sdp
  "Minimal WebRTC SDP Offer parser & ICE-Lite + DTLS-SRTP Answer generator for WHEP/WHIP."
  (:require [clojure.string :as str]))

(set! *warn-on-reflection* true)

(defn parse-offer
  "Extract {:video-mid :h264-pt :h264-fmtp :client-ufrag :client-pwd} from a browser SDP Offer."
  [^String sdp]
  (let [lines (str/split-lines (or sdp ""))]
    (loop [xs lines in-vid? false acc {:video-mid "0" :h264-pts [] :fmtps {} :client-ufrag nil :client-pwd nil}]
      (if (empty? xs)
        (let [pts (:h264-pts acc)
              ;; Prefer packetization-mode=1 H.264 payload type
              best-pt (or (some (fn [pt]
                                  (when (some-> (get (:fmtps acc) pt) (str/includes? "packetization-mode=1"))
                                    pt))
                                pts)
                          (first pts)
                          96)]
          {:video-mid    (:video-mid acc)
           :h264-pt      best-pt
           :h264-fmtp    (or (get (:fmtps acc) best-pt)
                             "level-asymmetry-allowed=1;packetization-mode=1;profile-level-id=42e01f")
           :client-ufrag (:client-ufrag acc)
           :client-pwd   (:client-pwd acc)})
        (let [line (str/trim (first xs))
              m?   (str/starts-with? line "m=")]
          (cond
            m?
            (recur (rest xs) (str/starts-with? line "m=video") acc)

            (and (nil? (:client-ufrag acc)) (str/starts-with? line "a=ice-ufrag:"))
            (recur (rest xs) in-vid? (assoc acc :client-ufrag (subs line 12)))

            (and (nil? (:client-pwd acc)) (str/starts-with? line "a=ice-pwd:"))
            (recur (rest xs) in-vid? (assoc acc :client-pwd (subs line 10)))

            (and in-vid? (str/starts-with? line "a=mid:"))
            (recur (rest xs) in-vid? (assoc acc :video-mid (subs line 6)))

            (and in-vid? (str/starts-with? line "a=rtpmap:"))
            (if-let [[_ pt-s codec] (re-find #"a=rtpmap:(\d+)\s+([^/\s]+)" line)]
              (if (= "h264" (str/lower-case codec))
                (recur (rest xs) in-vid? (update acc :h264-pts conj (Integer/parseInt pt-s)))
                (recur (rest xs) in-vid? acc))
              (recur (rest xs) in-vid? acc))

            (and in-vid? (str/starts-with? line "a=fmtp:"))
            (if-let [[_ pt-s params] (re-find #"a=fmtp:(\d+)\s+(.*)" line)]
              (recur (rest xs) in-vid? (assoc-in acc [:fmtps (Integer/parseInt pt-s)] params))
              (recur (rest xs) in-vid? acc))

            :else
            (recur (rest xs) in-vid? acc)))))))

(defn build-answer
  "Generate a Chrome/Edge/Firefox-compatible ICE-Lite + DTLS-SRTP SDP Answer.
   `mode`: :play (WHEP -> a=sendonly) | :publish (WHIP -> a=recvonly)."
  [{:keys [mode video-mid h264-pt h264-fmtp ice-ufrag ice-pwd fingerprint
           candidate-ip candidate-port ssrc]
    :or   {video-mid "0" h264-pt 96 candidate-ip "127.0.0.1" ssrc 0x11223344}}]
  (let [dir (if (= mode :publish) "recvonly" "sendonly")]
    (str/join
     "\r\n"
     (concat
      ["v=0"
       (str "o=srs-clj " (System/currentTimeMillis) " 2 IN IP4 " candidate-ip)
       "s=srs-clj-webrtc"
       "t=0 0"
       "a=ice-lite"
       (str "a=group:BUNDLE " video-mid)
       (str "m=video 9 UDP/TLS/RTP/SAVPF " h264-pt)
       (str "c=IN IP4 " candidate-ip)
       "a=rtcp:9 IN IP4 0.0.0.0"
       (str "a=ice-ufrag:" ice-ufrag)
       (str "a=ice-pwd:" ice-pwd)
       "a=ice-options:trickle"
       (str "a=fingerprint:sha-256 " fingerprint)
       "a=setup:passive"
       (str "a=mid:" video-mid)
       (str "a=" dir)
       "a=rtcp-mux"
       (str "a=rtpmap:" h264-pt " H264/90000")
       (str "a=fmtp:" h264-pt " " h264-fmtp)]
      (when (= mode :play)
        [(str "a=ssrc:" (bit-and 0xFFFFFFFF (long ssrc)) " cname:srs-clj")
         (str "a=ssrc:" (bit-and 0xFFFFFFFF (long ssrc)) " msid:srs-clj video0")])
      [(str "a=candidate:1 1 udp 2130706431 " candidate-ip " " candidate-port " typ host")
       ""]))))
