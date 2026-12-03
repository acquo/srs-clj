(ns srs.publisher.flv-relay
  "Pure Clojure FLV file / HTTP(S)-FLV to RTMP publisher (zero FFmpeg, zero re-encoding).
   Reads FLV tags from a local .flv file (with optional --loop) or a live HTTP(S)-FLV URL
   and publishes them in real time to an RTMP server."
  (:require [clojure.string :as str]
            [srs.flv.demuxer :as demux]
            [srs.moq.client :as moq-client]
            [srs.rtmp.client :as rtmp]
            [srs.srt.client :as srt-client])
  (:import [java.io BufferedInputStream DataInputStream FileInputStream]))

(set! *warn-on-reflection* true)

(defn- open-flv-source!
  [^String source]
  (if (or (str/starts-with? source "http://")
          (str/starts-with? source "https://"))
    (demux/open-http-flv! source)
    (let [fis (FileInputStream. source)
          dis (DataInputStream. (BufferedInputStream. fis 65536))
          hdr (byte-array 13)]
      (.readFully dis hdr)
      (when-not (and (= (aget hdr 0) (byte \F))
                     (= (aget hdr 1) (byte \L))
                     (= (aget hdr 2) (byte \V)))
        (.close fis)
        (throw (ex-info (str "Invalid FLV file header: " source) {:source source})))
      {:dis    dis
       :stream fis
       :close! (fn [] (try (.close fis) (catch Exception _ nil)))})))

(defn relay-flv!
  "Push a local .flv file or live HTTP(S)-FLV stream to `rtmp-url` in real time.
   Options: {:loop? false :max-frames nil :running? (atom true)}."
  [^String source ^String rtmp-url {:keys [loop? max-frames running?]
                                    :or   {loop? false running? (atom true)}}]
  (let [client   (cond
                   (str/starts-with? rtmp-url "moq://") (moq-client/connect-publish! rtmp-url)
                   (str/starts-with? rtmp-url "srt://") (srt-client/connect-publish! rtmp-url)
                   :else                                (rtmp/connect-publish! rtmp-url))
        send-fn  (case (:protocol client)
                   :moq moq-client/send-tag!
                   :srt srt-client/send-tag!
                   rtmp/send-tag!)
        is-http? (or (str/starts-with? source "http://")
                     (str/starts-with? source "https://"))
        start-ns (System/nanoTime)]
    (println (str "FLV Relay connected -> " rtmp-url))
    (println (str "  Source: " source (when (and loop? (not is-http?)) " (looping)")))
    (try
      (let [result
            (loop [ts-offset 0
                   total-tags 0]
              (if (or (not @running?)
                      (and max-frames (>= total-tags (long max-frames))))
                {:tags total-tags :ts-offset ts-offset}
                (let [src (open-flv-source! source)
                      pass-res
                      (try
                        (let [base-ts (volatile! nil)
                              base-ns (volatile! nil)]
                          (loop [cnt     total-tags
                                 last-ts 0]
                            (if (or (not @running?)
                                    (and max-frames (>= cnt (long max-frames))))
                              {:tags cnt :last-ts last-ts}
                              (if-let [tag (demux/read-tag (:dis src))]
                                (let [mtype  (long (:message-type-id tag))
                                      raw-ts (long (or (:timestamp tag) 0))]
                                  (if (or (= mtype 8) (= mtype 9) (= mtype 18))
                                    (do
                                      (when (and (or (= mtype 8) (= mtype 9)) (pos? raw-ts))
                                        (when (nil? @base-ts)
                                          (vreset! base-ts raw-ts)
                                          (vreset! base-ns (System/nanoTime)))
                                        (let [rel-ms     (- raw-ts ^long @base-ts)
                                              elapsed-ms (quot (- (System/nanoTime) ^long @base-ns) 1000000)
                                              wait-ms    (- rel-ms elapsed-ms)]
                                          (when (and (> wait-ms 2) (< wait-ms 5000))
                                            (Thread/sleep wait-ms))))
                                      (let [out-ts (if (= mtype 18) 0 (+ (long ts-offset) raw-ts))]
                                        (send-fn client (assoc tag :timestamp out-ts)))
                                      (recur (inc cnt) (max last-ts raw-ts)))
                                    (recur cnt last-ts)))
                                {:tags cnt :last-ts last-ts}))))
                        (finally
                          ((:close! src))))]
                  (if (and loop? (not is-http?) @running?
                           (or (nil? max-frames) (< (long (:tags pass-res)) (long max-frames))))
                    (recur (+ (long ts-offset) (long (:last-ts pass-res)) 33) (long (:tags pass-res)))
                    {:tags (:tags pass-res)}))))
            elapsed-s (/ (- (System/nanoTime) start-ns) 1e9)]
        (println (format "FLV Relay finished cleanly. Sent %d tags in %.2fs." (:tags result) elapsed-s))
        result)
      (finally
        ((:close! client))))))
