(ns partA
  (:require [clojure.string :as str]
            [common :as common]))

(defn solve
  [s]
  (println s))

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      str/split-lines
      common/parse-input
      solve))
)