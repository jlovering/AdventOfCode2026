(ns partB-test
  (:require [clojure.test :refer [deftest is]]
            partB))

(deftest ^{:part :partB} simple-test1
  (is (= 35332647 (partB/solve "[9] [*9] [/2] [1->9] [oct] [bksp]"))))