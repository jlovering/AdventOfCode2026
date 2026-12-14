(ns partB
  (:require [clojure.string :as str]
             [common :as common]
             [partA :as partA]
             [clojure.math :as math]))

(defn rotate-grid
  [grid rot]
  ;; #spy/d [rot]
  (let [degr (math/to-radians rot)
        cosO (math/cos degr)
        sinO (math/sin degr)]
    (into {} (for [[[x y] v] grid]
      {(list (-(int (* x cosO)) (int (* y sinO))) (+(int (* x sinO)) (int (* y cosO)))) v}
    ))
  )
)

(defn flip-grid
  [grid flip]
  (let [xmax (inc (apply max (map first (keys grid))))
        xmin (apply min (map first (keys grid)))
        ymax (inc (apply max (map second (keys grid))))
        ymin (apply min (map second (keys grid)))
        xspan (- xmax xmin)
        yspan (- ymax ymin)]
    (case flip
      :vert 
        (into {} (for [[[x y] v] grid]
          {(list x (- yspan y)) v}
        ))
      :horz
        (into {} (for [[[x y] v] grid]
          {(list (- xspan x) y) v}
        ))
      :none
        grid
    )
  )
)

(defn translate-grid
  [grid c1]
  (let [id1 (partA/get-grid-location grid 1)
        dx  (- (first c1) (first id1))
        dy  (- (second c1) (second id1))]
        (into {} (for [[[x y] v] grid]
          {(list (+ x dx) (+ y dy)) v}
        ))
  )
)

(defn rotate-to-orient
  [grid c1 c2 c3]

  (first (remove nil? (for [rot #{0 90 180 270}
                                          flip #{:vert :horz :none}]
          (let [fliprot (translate-grid (rotate-grid (flip-grid grid flip) rot) c1)]
            (if (and (= (partA/get-grid-location fliprot 1) c1) (= (partA/get-grid-location fliprot 2) c2) (= (partA/get-grid-location fliprot 3) c3)) fliprot)
          )
  )))
)

(defn solve
  [s c1 c2 c3 valid]
  (let [grid (->> s
    common/parse-input
    common/fully-hydrate
    partA/bfs-populate-from-corner-fast
    common/grid-draw
    )]
    (partA/get-grid-location (common/grid-draw (rotate-to-orient grid c1 c2 c3)) valid)
  )
)

(defn main
  []
  (println (as-> "input/input.txt" v
      (slurp v)
      (solve v '(47 30) '(29 59) '(56 35) 2026)))
)