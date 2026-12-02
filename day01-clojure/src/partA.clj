(ns partA
  (:require [clojure.string :as str]
            [common :as common]))

(defn solve
  [s]
  (reduce (fn 
            [m r]
            (let [[k v] r] 
              (* k m)))
          1
          (->> (frequencies s)
                 (sort-by val >)
                 (take 3)))
)

(defn main
  []
  (println (-> "input/input.txt"
               slurp
               str/split-lines
               common/parse-input
               solve)))