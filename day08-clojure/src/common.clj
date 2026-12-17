(ns common
  (:require [clojure.string :as str]))

(defn parse-input
  [s]
  (into {} (for [l (str/split-lines s)]
    (condp re-find l
      #"Seed: ([a-z]+)" :>> (fn [[_ seed]] {:seed (vec seed)})
      #"Password start: ([0-9]+)" :>> (fn [[_ num]] {:start (dec (parse-long num))})
      #"Password length: ([0-9]+)" :>> (fn [[_ num]] {:length (parse-long num)})
    )
  ))
)