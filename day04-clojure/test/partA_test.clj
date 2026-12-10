(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} simple-test1
  (is (= 3 (partA/solveSingle "rgbrgbrgbr"))))

(deftest ^{:part :partA} simple-test2
  (is (= 5 (partA/solveSingle "o??v???y"))))

(deftest ^{:part :partA} simple-test3
  (is (= 4 (partA/solveSingle "??bg?v??"))))

(deftest ^{:part :partA} simple-test4
  (is (= 1 (partA/solveSingle "??b?????"))))

(deftest ^{:part :partA} simple-test5
  (is (= 1 (partA/solveSingle "???"))))

(deftest ^{:part :partA} simple-test6
  (is (= 2 (partA/solveSingle "?rv"))))

(deftest ^{:part :partA} compound-test1
  (is (= 16 (partA/solve "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"))))