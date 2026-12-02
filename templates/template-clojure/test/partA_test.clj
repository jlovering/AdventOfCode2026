(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} simple-test1
  (is (= "A" (partA/solve "A"))))