(ns partA
  (:require [clojure.string :as str]
            [common :as common]))

(defn parse-line
  [s]

  ;; #spy/d s
  (condp re-find s
    #"acc = acc \+ (-?[0-9]+) if acc < (-?[0-9]+)" :>> (fn [[_ x y]] (fn [acc] (if (< acc (parse-long y)) (+ acc (parse-long x)) acc)))
    #"acc = acc \+ (-?[0-9]+) if acc > (-?[0-9]+)" :>> (fn [[_ x y]] (fn [acc] (if (> acc (parse-long y)) (+ acc (parse-long x)) acc)))
    #"acc = acc \+ (-?[0-9]+)" :>> (fn [[_ x]] (fn [acc] (+ acc (parse-long x))))
    #"acc = (-?[0-9]+) - acc if acc < (-?[0-9]+)" :>> (fn [[_ x y]] (fn [acc] (if (< acc (parse-long y)) (- (parse-long x) acc) acc)))
    #"acc = (-?[0-9]+) - acc if acc > (-?[0-9]+)" :>> (fn [[_ x y]] (fn [acc] (if (> acc (parse-long y)) (- (parse-long x) acc) acc)))
    #"acc = (-?[0-9]+) - acc" :>> (fn [[_ x]] (fn [acc] (- (parse-long x) acc)))
    (throw (Exception. (str "Unknown input: " s))) ;; should never happen
  )
)

(defn solve
  [inst init]

  ;; #spy/d inst
  ;; #spy/d init
  (reduce (fn [acc i] (i acc)) init inst)
)

(defn main
  []
  (println (as-> "input/input.txt" v
      (slurp v)
      ;; str/split-lines
      (common/parse-input v parse-line)
      (solve v 2026)))
)