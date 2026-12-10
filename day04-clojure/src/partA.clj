(ns partA
  (:require [clojure.string :as str]
            [common :as common]))

(defn solveSingle
  [s]
  (common/solveSingle s)
)

(defn solve
  [s]
  (reduce + (->> s
    str/split-lines
    common/parse-input
    (map common/solveSingle)))
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      solve))
)