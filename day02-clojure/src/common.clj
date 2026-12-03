(ns common
  (:require [clojure.string :as str]))

(defn parse-input
  [s]
  s)

(def lights "roygbv")

(defn distance
  [o t]
  ;; #spy/d o
  ;; #spy/d t
  (let [od (str/index-of lights (str o))
        td (str/index-of lights (str t))]
    (cond 
      (= o t)
        (count lights)    
      (< od td)
        (- td od)
      (> od td)
        (+ (- (count lights) od) td)
    )
  )
)