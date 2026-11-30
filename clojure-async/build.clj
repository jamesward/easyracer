(ns build
  "Builds an AOT-compiled uberjar: clojure -T:build uber"
  (:require [clojure.tools.build.api :as b]))

(def class-dir "target/classes")
(def uber-file "target/easyracer.jar")
(def basis (delay (b/create-basis {:project "deps.edn"})))

(defn clean [_]
  (b/delete {:path "target"}))

(defn uber [_]
  (clean nil)
  (b/copy-dir {:src-dirs ["src/main/clojure"] :target-dir class-dir})
  (b/compile-clj {:basis @basis
                  :ns-compile '[info.jab.easyracer.scenarios]
                  :class-dir class-dir})
  (b/uber {:class-dir class-dir
           :uber-file uber-file
           :basis @basis
           :main 'info.jab.easyracer.scenarios}))
