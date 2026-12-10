(defproject adventofcode "0.1.0-SNAPSHOT"
  :description "adventofcode"
  :url "git@github.com:jlovering/AdventOfCode2026"
  :dependencies [[org.clojure/clojure "1.12.0"]]
  :jvm-opts ["-Xss16m"]
  :test-selectors {:partA (fn [m] (= (:part m) :partA))
                   :partB (fn [m] (= (:part m) :partB))})
