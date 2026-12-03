(ns partB
  (:require [clojure.string :as str]
             [common :as common]))

(defn best-next
  [c a]
    (first (sort-by (fn 
      [x]
      (common/distance c x)) 
      > 
      a)
    )
)

(defn solve-internal
  [c s]
  ;; (- (* (count s) (count common/lights)) (count (frequencies s)))
  (if (= 0 (count s)) 
    0
    (let [f (frequencies s)]
      (let [bn (best-next c (keys f))]
        (+ (common/distance c bn) (* (count common/lights) (dec (get f bn))) (solve-internal bn (str/replace s (str bn) "")))
      )
    )
  )
)

(defn solve
  [s]
  (solve-internal \r s)
)

(defn main
  []
  (println (as-> "input/input.txt" v
                (slurp v)
                (str/replace v #"\n" "")
                (solve v)
                ))
)