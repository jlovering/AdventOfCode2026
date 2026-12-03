(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} simple-test1
  (is (= 16 (partA/solve "obbvb"))))

(deftest ^{:part :partA} simple-test1
  (is (= 11 (partA/solve "roygbv"))))

(deftest ^{:part :partA} simple-test2
  (is (= 30 (partA/solve "vbgyor"))))

(deftest ^{:part :partA} simple-test3
  (is (= 35 (partA/solve "vvvvvv"))))