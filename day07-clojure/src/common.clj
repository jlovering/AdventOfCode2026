(ns common
  (:require [clojure.string :as str]))

(defn parse-line
  [s]
    (condp re-find s
      #"([A-Z]+) is at ([0-9]+),([0-9]+)" :>> (fn [[_ tag x y]] {tag (list {:type :concrete :coord (list (parse-long x) (parse-long y))})})
      #"([A-Z]+) is ([+-][0-9]+),([+-][0-9]+) from ([A-Z]+)" :>> (fn [[_ tag x y source]] {tag (list {:type :relative :rel {:source source :offset (list (parse-long x) (parse-long y))}})})
      #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" :>> (fn [[_ tag a b]] {tag (list {:type :interpolate :inter {:a a :b b}})})
      (throw (Exception. (str "Unknown input: " s))) ;; should never happen
    )
)

(defn parse-input
  [s]
  (apply merge-with concat (for [l (str/split-lines s)]
    (parse-line l) 
  ))
)