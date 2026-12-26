(ns common
  (:require [clojure.string :as str]
            [clojure.math :as math]))

(defn split-multi
  [mgrid]

  ;; #spy/d mgrid
  (let [xmax (inc (apply max (map first (keys mgrid))))
        subgrid-count (count (filter #(= :robot %) (vals mgrid)))
        span (int (/ xmax subgrid-count))]

    (for [gc (range subgrid-count)]
      (into {} (filter (fn [[[x y] v]] (<= (* gc span) x (* (inc gc) span))) mgrid))
    )
  )
)

;; returns a 'board' which is a collection all all the multi grids
(defn parse-input
  [s]
  
  (for [grid (str/split s #"\n\n")]
    (let [lines (str/split-lines grid)]
        (apply merge (for [[y line] (zipmap (range (count lines)) lines)]
          (apply merge (for [[x c] (zipmap (range (count line)) (vec line))]
            { (list x y)
              (cond
                (= c \#) :wall
                (= c \.) :path
                (= c \S) :shelter
                (= c \@) :robot
                :else (throw (ex-info "Bad input" {:c c}))
              )
            }
          ))
        ))
    )
  )
)

(defn draw-grid
  [grid]
  ;; #spy/d grid

  (def gridstrmap {
                    :wall "#"
                    :path "."
                    :shelter "S"
                    :robot "@"
                  })

  (if (not (nil? grid))
    (let [xmax (inc (apply max (map first (keys grid))))
          xmin (apply min (map first (keys grid)))
          ymax (inc (apply max (map second (keys grid))))
          ymin (apply min (map second (keys grid)))
          xcolspan (inc (int (math/log10 xmax)))
          ycolspan (inc (int (math/log10 ymax)))]
      (println xmin xmax ymin ymax)

      (printf (str "%" ycolspan "s ") (apply str (repeat ycolspan ".")))
      (doseq [x (range xmin xmax)]
        (printf (str "%" xcolspan "d ") x)
      )
      (flush)
      (println "")
      (doseq [y (range ymin ymax)]
        (do
          (printf (str "%" ycolspan "d ") y)
          (doseq [x (range xmin xmax)]
            (if (contains? grid (list x y))
              (printf (str "%" xcolspan "s ") (gridstrmap (get grid (list x y))))
              (printf (str "%" xcolspan "d ") "")
            )
          )
          (println "")
        )
      )
    )
  )
  grid
)