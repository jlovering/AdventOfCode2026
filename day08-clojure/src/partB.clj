(ns partB
  (:require [clojure.string :as str]
             [common :as common]
             [partA :as partA]))

(defn solve
  [s]
  (println s))

(defn main
  []
  (println (as-> "input/input.txt" v
      (slurp v)
      (common/parse-input v)
      (assoc v :start (+ (v :start) 100000000000000))
      (partA/solve v)))
)