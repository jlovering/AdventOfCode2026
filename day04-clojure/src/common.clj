(ns common
  (:require [clojure.string :as str]))

(defn parse-input
  [s]
  s)

(defn parse-inputb
  [s]
  (str/replace s #"[\n]+" "")
)

(defn empty-equal? 
  [c]
  (or (empty? c) (apply = c))
)

(defn solveSinglePN
  [n s]
  (let [p (partition-all n s)]
    (every? true? (map (fn [i]
                         (empty-equal? 
                            (remove #(or (= \? %) (nil? %)) 
                            (map #(nth % i nil) p)))
                      )
                    (range n)
                  )
    )
  )
)

(defn solveSingle-internal
  [n s]
  (if (<= n (count s))
    (if (solveSinglePN n s)
      n
      (solveSingle-internal (inc n) s)
    )
    nil
  )
)

(defn solveSingle
  [s]
  (solveSingle-internal 1 s)
)