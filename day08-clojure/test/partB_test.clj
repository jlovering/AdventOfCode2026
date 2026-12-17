(ns partB-test
  (:require [clojure.test :refer [deftest is]]
            partB))

(deftest ^{:part :partB} simple-test1
  (is (= "A" (partB/solve "A"))))