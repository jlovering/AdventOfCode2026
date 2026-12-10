(ns partB
  (:require [clojure.string :as str]
             [common :as common]))

(defn solve
  [s]
  (->> s
    common/parse-inputb
    common/solveSingle)
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      solve))
)