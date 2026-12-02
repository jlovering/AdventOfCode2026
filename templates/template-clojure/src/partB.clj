(ns partB
  (:require [clojure.string :as str]
             [common :as common]))

(defn solve
  [s]
  (println s))

(defn main
  []
  (-> "input/input.txt"
      slurp
      str/split-lines
      common/parse-input
      solve))