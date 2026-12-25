(ns partA
  (:require [clojure.string :as str]
            [common :as common]))

(defn solve-grid
  [grid]

  (def delta-map {
    '(-1,0) :left 
    '(1,0) :right 
    '(0,-1) :up 
    '(0,1) :down
    })

  (loop [g grid]
    (defn solve-square
      [x y]
      ;; #spy/d [x y]

      (defn solve-con
        [restrict cg]

        ;; (defn LJ7FI-
        ;;   [vert horz]
        ;;   (if (= restrict :firm)
        ;;     (and 
        ;;       (= (cg vert) :firm)
        ;;       (= (cg horz) :firm)
        ;;     )
        ;;     (and 
        ;;       (or (= (cg vert) :firm) (= (cg vert) :con))
        ;;       (or (= (cg horz) :firm) (= (cg horz) :con))
        ;;     )
        ;;   )
        ;; )

        (defn LJ7FI-
          [d1 d2]
          (if (= restrict :firm)
            (and 
              (= (cg d1) :firm)
              (= (cg d2) :firm)
            )
            ;; (or
              (and 
                (or (= (cg d1) :firm) (= (cg d1) :con))
                (or (= (cg d2) :firm) (= (cg d2) :con))
              )
          )
        )

        (cond
          (LJ7FI- :up :right) {(list x y) :L}
          (LJ7FI- :up :left) {(list x y) :J}
          (LJ7FI- :down :right) {(list x y) :F}
          (LJ7FI- :down :left) {(list x y) :7}
          (LJ7FI- :up :down) {(list x y) :I}
          (LJ7FI- :left :right) {(list x y) :-}
        )
      )

      (defn cond-check
        [np dir]

        (cond
          (and (= dir :left) (= (g np) :L)) true
          (and (= dir :left) (= (g np) :F)) true
          (and (= dir :left) (= (g np) :-)) true
          (and (= dir :right) (= (g np) :J)) true
          (and (= dir :right) (= (g np) :7)) true
          (and (= dir :right) (= (g np) :-)) true
          (and (= dir :up) (= (g np) :7)) true
          (and (= dir :up) (= (g np) :F)) true
          (and (= dir :up) (= (g np) :I)) true
          (and (= dir :down) (= (g np) :L)) true
          (and (= dir :down) (= (g np) :J)) true
          (and (= dir :down) (= (g np) :I)) true
          :else false
        )
      )

      (let [congrid (apply merge (for [[[dx dy] dir] delta-map
            :let [
              np (list (+ x dx) (+ y dy))
            ]
          ]
          (cond
            (not (contains? g np)) {dir :nc}
            (= (g np) :obs) {dir :nc}
            (= (g np) :unset) {dir :con}
            (cond-check np dir) {dir :firm}
            :else {dir :nc}
          )
        ))]
        ;; #spy/p congrid
        (let [freqs (frequencies (vals congrid))]
          (cond
            (= 2 (get freqs :firm 0)) (solve-con :firm congrid)
            (= 2 (+ (get freqs :firm 0) (get freqs :con 0))) (solve-con :any congrid)
            :else nil
          )
        )
      )
    )

    (let [new (remove nil? (for [[[x y] v] g
          :when (= v :unset)]
          (solve-square x y)
        ))
        ng (into g new)
        ]
      ;; #spy/p ng
      ;; (common/draw-grid ng)
      (if (= 0 (count new))
        ng
        (recur ng)
      )
    )
  )
)

(defn compute-grid-cost
  [g]
  
  (def comptimemap {
    :I  2
    :-  3
    :F  5
    :7  7
    :L  11
    :J  13
  })

  (apply + (for [[[x y] v] g :when (not (or (= v :unset) (= v :obs)))]
    (* (+ 1 y (* 1000 x)) (comptimemap v))
  ))
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      common/parse-input
      common/draw-grid
      solve-grid
      common/draw-grid
      compute-grid-cost
      ))
)