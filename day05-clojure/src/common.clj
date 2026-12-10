(ns common
  (:require [clojure.string :as str]))

(defn parse-input
  [s]
  (for [f (str/split s #" ")]
    (do
      (condp re-find f
        #"\[([0-9]+)\]" :>> (fn [[_ num]] (fn [v] (+ (* v 10) (parse-long num))))
        #"\[\*([0-9]+)\]" :>> (fn [[_ num]] (fn [v] (* v (parse-long num))))
        #"\[/([0-9]+)\]" :>> (fn [[_ num]] (fn [v] (int (/ v (parse-long num)))))
        #"\[([0-9]+)->([0-9]+)\]" :>> (fn [[_ num1 num2]] 
            (fn [v]
              (parse-long (str/replace (str v) num1 num2))
            )
          )
        #"\[oct\]" :>> (fn [_] 
            (fn [v]
              (parse-long (Long/toString v 8))
            )
          )
        #"\[bksp\]" :>> (fn [_] (fn [v] (int (/ v 10))))
        (throw (Exception. (str "Unknown input: " f))) ;; should never happen
      )
    )
  )
)