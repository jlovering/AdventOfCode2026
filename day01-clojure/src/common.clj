(ns common
  (:require [clojure.string :as str]))

(defn parse-input
  [s] 
  (map parse-long s)
  )