(ns partA
  (:require [clojure.string :as str]
            [common :as common]
            [clojure.math :as math]))

;; We need to solve 2 things for a given number: what iteration of the generation it came from and what index in that iteration it was
;; From there we now know the exact source as the iteration is the index of the source start and the source char is iteration # - index
;; We can cache any number we have already solved, as well we will cache the iteration lookup (as once one number in an iteration is solved all numbers are)
(defn solve
  [s]
  ;; #spy/d s

  (let [genstr (atom {})
        iterations (atom {})
        seed-len  (count (s :seed))]

    (defn finditr
      [idx]

      ;; #spy/d idx
      (if (contains? @iterations idx)
        (get @iterations idx)
        (if (>= idx seed-len)
          (when-some [[itr f] (first (remove nil? (for [f (range 0 idx)]
              (let [root      (+ 1 (* 8 (- (- idx f) seed-len)))
                    intsqroot (int (math/sqrt root))]
                (if (= (* intsqroot intsqroot) root)
                  [(/ (+ 1 intsqroot) 2) f]
                )
              )
              )))]
            (doseq [i (range (- idx f) (+ (- idx f) itr))
                    :let [j (- i (- idx f))]]
              (swap! iterations assoc i [itr j])
            )
            [itr f]
          )
          [0 idx]
        )
      )
    )

    (defn findstr
      [idx]

      ;; #spy/d idx

      (if (contains? @genstr idx)
        (get @genstr idx)
        (let [[itr f] (finditr idx)]
          (if (> itr 0)
            (findstr (+ (dec itr) (- (dec itr) f)))
            (let [str (nth (s :seed) f)]
              (swap! genstr assoc idx str)
              str
            )
          )
        )
      )
    )

    (apply str (for [idx (range (s :start) (+ (s :start) (s :length)))]
      (findstr idx)
    ))
  )
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      common/parse-input
      solve))
)