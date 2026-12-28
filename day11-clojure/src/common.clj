(ns common
  (:require [clojure.string :as str]))

(defn parse-input
  [s parse-line]

  ;; #spy/d s
  (for [line (str/split-lines s)]
    (parse-line line)
  )  
)