(ns common
  (:require [clojure.string :as str]
            [clojure.set :as set]))

(defn parse-line
  [s]
  (let [[node links] (str/split s #"-")]
    {(parse-long node) (into #{} (map parse-long (str/split links #",")))}
  )
)

(defn parse-input
  [s]
  (->> s
    str/trim
    str/split-lines
    (map parse-line)
    (into {})
  )
)

(defn fully-hydrate
  [refset]
  (apply merge-with set/union refset (for [ref (keys refset)]
      (apply merge-with set/union (for [link (get refset ref)]
        {link #{ref}} 
      ))
    )
  )
)

(defn grid-draw
  [grid]
  ;; #spy/d grid
  (let [xmax (inc (apply max (map first (keys grid))))
        xmin (apply min (map first (keys grid)))
        ymax (inc (apply max (map second (keys grid))))
        ymin (apply min (map second (keys grid)))]
    (println xmin xmax ymin ymax)

    (print ".. ")
    (doseq [x (range xmin xmax)]
      (printf "%5d " x)
    )
    (flush)
    (println "")
    (doseq [y (range ymin ymax)]
      (do
        (printf "%2d " y)
        (doseq [x (range xmin xmax)]
          (if (contains? grid (list x y))
            (printf "%5d " (get grid (list x y)))
            (printf "%5s " "")
          )
        )
        (println "")
      )
    )
  )
  grid
)