(ns partA
  (:require [clojure.string :as str]
            [common :as common]))

(defn equation-builder
  [instructions start]
  ;; #spy/d [start]

  (defn equation-builder-helper
    [node]
    
    ;; #spy/d [node]

    (defn relative
      [source [dx dy]]
      ;; #spy/d [source [dx dy]]
      (let [[sx sy] (equation-builder-helper source)]
        (list (+ sx dx) (+ sy dy))
      )
    )

    (defn interpolate
      [s1 s2]
      ;; #spy/d [s1 s2]
      (let [[s1x s1y] (equation-builder-helper s1)
            [s2x s2y] (equation-builder-helper s2)]
        (list (int (/ (+ s1x s2x) 2)) (int (/ (+ s1y s2y) 2)))
      )
    )

    (let [inst (first (get instructions node))]
      ;; #spy/p inst
      (case (get inst :type)
      :concrete (get inst :coord)
      :relative (relative (get (get inst :rel) :source) (get (get inst :rel) :offset))
      :interpolate (interpolate (get (get inst :inter) :a) (get (get inst :inter) :b))
      )
    )
  )

  (equation-builder-helper start)
)

(defn solve
  [s]
  (equation-builder (common/parse-input s) "SHOVEL")
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      solve))
)