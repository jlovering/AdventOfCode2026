(ns partA
  (:require [clojure.string :as str]
            [common :as common]))

(defn solve
  [s]
  (let [grid (get s :grid)
        width (get s :width)
        height (get s :height)]
    (reduce + (flatten (for [
          x (range width)
          y (range height)]
          (for [l (range 1 (min (- width x) (- height y)))]
            (let [
              tlg (get grid {:x x :y y})
              trg (get grid {:x (+ x l) :y y})
              blg (get grid {:x x :y (+ y l)})
              brg (get grid {:x (+ x l) :y (+ y l)})]
              (if (= tlg trg blg brg \#)
                1
                0
              )
            )
          )
        )
      )
    )
  )
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      common/parse-input
      solve))
)