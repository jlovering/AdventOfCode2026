(ns common
  (:require [clojure.string :as str]))

(defn parse-input
  [s]
  (let [lines (str/split-lines s)]
      (apply merge (for [[y line] (zipmap (range (count lines)) lines)]
        (apply merge (for [[x c] (zipmap (range (count line)) (vec line))]
          { (list x y)
            (cond
              (= c \.) :unset
              (= c \#) :obs
              (= c \F) :F
              (= c \L) :L
              (= c \J) :J
              (= c \7) :7
              (= c \-) :-
              (= c \|) :I
              :else (throw (ex-info "Bad input" {:c c}))
            )
          }
        ))
      ))
  )
)

(defn draw-grid
  [grid]
  ;; #spy/d grid

  (def gridstrmap {
                      :obs "#"
                      :unset "."
                      :7 "7"
                      :J "J"
                      :F "F"
                      :L "L"
                      :- "-"
                      :I "|"})

  (if (not (nil? grid))
    (let [xmax (inc (apply max (map first (keys grid))))
          xmin (apply min (map first (keys grid)))
          ymax (inc (apply max (map second (keys grid))))
          ymin (apply min (map second (keys grid)))]
      (println xmin xmax ymin ymax)

      (print ". ")
      (doseq [x (range xmin xmax)]
        (printf "%1d " x)
      )
      (flush)
      (println "")
      (doseq [y (range ymin ymax)]
        (do
          (printf "%1d " y)
          (doseq [x (range xmin xmax)]
            (if (contains? grid (list x y))
              (printf "%1s " (gridstrmap (get grid (list x y))))
              (printf "%1s " "")
            )
          )
          (println "")
        )
      )
    )
  )
  grid
)