(ns partB
  (:require [clojure.string :as str]
             [common :as common]))

(defn solve
  [s]
  (let [grid (get s :grid)
        width (get s :width)
        height (get s :height)]
    (reduce + (flatten (for [p (keys grid)]
          (let [x (get p :x)
                y (get p :y)]
            (for [l (range 1 (min width height))
                  skew (range l)]
              (let [
                dx (- l skew)
                dy skew
                tl {:x x :y y}
                tr {:x (+ x dx) :y (+ y dy)}
                bl {:x (- (+ x dx) dy) :y (+ (+ y dy) dx)}
                br {:x (- x dy) :y (+ y dx)}
                tlg (get grid tl)
                trg (get grid tr)
                blg (get grid bl)
                brg (get grid br)
                ]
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
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      common/parse-input
      solve))
)