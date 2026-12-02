(ns srs.flv.demuxer
  "Pure Clojure HTTP(S)-FLV stream demuxer (zero FFmpeg/ffprobe dependency).
   Connects via java.net.http.HttpClient, parses the 13-byte FLV header, decodes
   onMetaData via srs.rtmp.amf0, and yields FLV tags (audio=8, video=9, script=18)."
  (:require [srs.rtmp.amf0 :as amf0])
  (:import [java.io BufferedInputStream DataInputStream EOFException InputStream]
           [java.net URI]
           [java.net.http HttpClient HttpClient$Redirect HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration]))

(set! *warn-on-reflection* true)

(def ^:private ^HttpClient shared-http
  (-> (HttpClient/newBuilder)
      (.followRedirects HttpClient$Redirect/NORMAL)
      (.connectTimeout (Duration/ofSeconds 10))
      (.build)))

(defn open-http-flv!
  "Open an HTTP(S) FLV stream, validate the 13-byte FLV header, and return {:dis :stream :close!}."
  [^String url]
  (let [req  (-> (HttpRequest/newBuilder (URI/create url))
                 (.GET)
                 (.header "User-Agent" "srs-clj-player/0.7")
                 (.build))
        resp (.send shared-http req (HttpResponse$BodyHandlers/ofInputStream))
        code (.statusCode resp)]
    (when (not= 200 code)
      (throw (ex-info (str "HTTP-FLV request failed with status " code) {:status code :url url})))
    (let [^InputStream raw-is (.body resp)
          dis (DataInputStream. (BufferedInputStream. raw-is 65536))
          hdr (byte-array 13)]
      (.readFully dis hdr)
      (when-not (and (= (aget hdr 0) (byte \F))
                     (= (aget hdr 1) (byte \L))
                     (= (aget hdr 2) (byte \V)))
        (.close raw-is)
        (throw (ex-info "Invalid FLV header signature" {:url url})))
      {:dis    dis
       :stream raw-is
       :close! (fn [] (try (.close raw-is) (catch Exception _ nil)))})))

(defn read-tag
  "Read the next FLV tag from DataInputStream.
   Returns {:message-type-id :timestamp :payload} (matching RTMP packet shape!) or nil on EOF."
  [^DataInputStream dis]
  (try
    (let [tag-type (.readUnsignedByte dis)
          d0       (.readUnsignedByte dis)
          d1       (.readUnsignedByte dis)
          d2       (.readUnsignedByte dis)
          data-len (bit-or (bit-shift-left d0 16) (bit-shift-left d1 8) d2)
          t0       (.readUnsignedByte dis)
          t1       (.readUnsignedByte dis)
          t2       (.readUnsignedByte dis)
          te       (.readUnsignedByte dis)
          ts       (bit-or (bit-shift-left te 24) (bit-shift-left t0 16) (bit-shift-left t1 8) t2)
          ;; Skip 3-byte StreamID
          _        (.readUnsignedByte dis)
          _        (.readUnsignedByte dis)
          _        (.readUnsignedByte dis)
          payload  (byte-array data-len)]
      (when (pos? data-len)
        (.readFully dis payload))
      ;; Skip 4-byte PreviousTagSize
      (.readInt dis)
      {:message-type-id tag-type
       :timestamp       ts
       :payload         payload})
    (catch EOFException _ nil)))

(defn parse-metadata-dimensions
  "Extract [width height] from an FLV script data (type 18) onMetaData tag, or nil."
  [{:keys [message-type-id ^bytes payload]}]
  (when (and (= 18 message-type-id) payload (pos? (alength payload)))
    (try
      (let [vals (amf0/decode-all payload)
            obj  (some #(when (map? %) %) vals)
            w    (get obj "width")
            h    (get obj "height")]
        (when (and (number? w) (number? h) (pos? (long w)) (pos? (long h)))
          [(long w) (long h)]))
      (catch Exception _ nil))))
