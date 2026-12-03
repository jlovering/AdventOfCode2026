(ns partB-test
  (:require [clojure.test :refer [deftest is]]
            partB))

(deftest ^{:part :partB} simple-test1
  (is (= 32 (partB/solve "rybryb"))))

(deftest ^{:part :partB} simple-test2
  (is (= 33 (partB/solve "vrvbvg"))))

(deftest ^{:part :partB} simple-test3
  (is (= 55 (partB/solve "groovyyoyo"))))

(deftest ^{:part :partB} simple-test4
  (is (= 103 (partB/solve "roygbvroygbvroygbv"))))