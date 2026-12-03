(ns build
  "tools.build script for AOT-compiled, direct-linked Uberjars (srs-player.jar & srs-server.jar).
   Usage:
     clojure -T:build player-uber
     clojure -T:build server-uber
     clojure -T:build all"
  (:require [clojure.tools.build.api :as b]))

(def ^:private class-dir "target/classes")
(def ^:private basis (delay (b/create-basis {:project "deps.edn"})))

(defn clean [_]
  (b/delete {:path "target"}))

(defn player-uber
  "AOT-compile srs.player.app with direct-linking into target/srs-player.jar."
  [_]
  (b/delete {:path class-dir})
  (b/copy-dir {:src-dirs ["src"] :target-dir class-dir})
  (b/compile-clj {:basis        @basis
                  :src-dirs     ["src"]
                  :ns-compile   ['srs.player.app]
                  :class-dir    class-dir
                  :java-opts    ["--enable-preview" "--enable-native-access=ALL-UNNAMED"]
                  :compile-opts {:direct-linking true}})
  (b/uber {:class-dir class-dir
           :uber-file "target/srs-player.jar"
           :basis     @basis
           :main      'srs.player.app})
  (println "Built AOT direct-linked uberjar: target/srs-player.jar"))

(defn server-uber
  "AOT-compile srs.main with direct-linking into target/srs-server.jar."
  [_]
  (b/delete {:path class-dir})
  (b/copy-dir {:src-dirs ["src" "resources"] :target-dir class-dir})
  (b/compile-clj {:basis        @basis
                  :src-dirs     ["src"]
                  :ns-compile   ['srs.main]
                  :class-dir    class-dir
                  :compile-opts {:direct-linking true}})
  (b/uber {:class-dir class-dir
           :uber-file "target/srs-server.jar"
           :basis     @basis
           :main      'srs.main})
  (println "Built AOT direct-linked uberjar: target/srs-server.jar"))

(defn publisher-uber
  "AOT-compile srs.publisher.app with direct-linking into target/srs-publisher.jar."
  [_]
  (b/delete {:path class-dir})
  (b/copy-dir {:src-dirs ["src"] :target-dir class-dir})
  (b/compile-clj {:basis        @basis
                  :src-dirs     ["src"]
                  :ns-compile   ['srs.publisher.app]
                  :class-dir    class-dir
                  :java-opts    ["--enable-preview" "--enable-native-access=ALL-UNNAMED"]
                  :compile-opts {:direct-linking true}})
  (b/uber {:class-dir class-dir
           :uber-file "target/srs-publisher.jar"
           :basis     @basis
           :main      'srs.publisher.app})
  (println "Built AOT direct-linked uberjar: target/srs-publisher.jar"))

(defn all [_]
  (clean nil)
  (player-uber nil)
  (publisher-uber nil)
  (server-uber nil))
