(ns partA
  (:require [clojure.string :as str]
            [common :as common]))

(defn neighbour-reduce
  [acc n]
  ;; #spy/d acc
  ;; #spy/d n
  (let [[c d] acc]
    [n (+ d (common/distance c n))])
)

(defn solve
  [s]
  (get (reduce neighbour-reduce ["r" 0] (map str s)) 1)
)

(defn main
  []
  (println (as-> "input/input.txt" v
                (slurp v)
                (str/replace v #"\n" "")
                (solve v)
                ))
)