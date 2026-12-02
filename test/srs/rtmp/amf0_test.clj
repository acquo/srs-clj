(ns srs.rtmp.amf0-test
  (:require [clojure.test :refer [deftest is testing]]
            [srs.rtmp.amf0 :as amf0]))

(deftest amf0-roundtrip-primitives-test
  (testing "Numbers, booleans, strings, null, undefined"
    (let [values ["connect" 1.0 true false nil :amf0/undefined "hello 世界"]
          bytes  (amf0/encode-all values)
          decoded (amf0/decode-all bytes)]
      (is (= values decoded)))))

(deftest amf0-roundtrip-objects-and-arrays-test
  (testing "Nested objects, ECMA arrays, and strict arrays"
    (let [ecma   (with-meta {"width" 1920.0 "height" 1080.0 "videocodecid" 7.0}
                   {:amf0/ecma-array true})
          values ["onMetaData"
                  ecma
                  {"app" "live" "tcUrl" "rtmp://127.0.0.1/live" "nested" {"a" 42.0}}
                  [1.0 "two" true nil]]
          bytes  (amf0/encode-all values)
          decoded (amf0/decode-all bytes)]
      (is (= "onMetaData" (nth decoded 0)))
      (is (= {"width" 1920.0 "height" 1080.0 "videocodecid" 7.0} (nth decoded 1)))
      (is (true? (:amf0/ecma-array (meta (nth decoded 1)))))
      (is (= {"app" "live" "tcUrl" "rtmp://127.0.0.1/live" "nested" {"a" 42.0}} (nth decoded 2)))
      (is (= [1.0 "two" true nil] (nth decoded 3))))))
