(ns common
  (:require [clojure.string :as str]))

(defn parse-input
  [s]
  (let [ls (str/split-lines s)]
    {:height (count ls) :width (count (first ls)) :grid 
      (reduce merge
        (for [y (range (count ls))
              x (range (count (first ls)))]
              (if (= (get (get ls y) x) \#)
                {{:x x :y y} (get (get ls y) x)}
                {}
              )
        )
      )
    }
  )
)