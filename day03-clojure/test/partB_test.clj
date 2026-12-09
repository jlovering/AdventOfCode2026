(ns partB-test
  (:require [clojure.test :refer [deftest is]]
            partB))

(deftest ^{:part :partB} simple-test1
  (is (= 1 (partB/solve (common/parse-input  "#...#
.....
.....
.....
#...#")))))

(deftest ^{:part :partB} simple-test2
  (is (= 1 (partB/solve (common/parse-input  ".#...
....#
.....
#....
...#.")))))

(deftest ^{:part :partB} simple-test3
  (is (= 1 (partB/solve (common/parse-input  "..#..
.....
#...#
.....
..#..")))))

(deftest ^{:part :partB} simple-test4
  (is (= 6 (partB/solve (common/parse-input  "#..#..#
.......
.......
#..#..#
.......
.......
#..#..#")))))

(deftest ^{:part :partB} simple-test5
  (is (= 6 (partB/solve (common/parse-input  "..#....
....#..
.#....#
...#...
#....#.
..#....
....#..")))))

(deftest ^{:part :partB} simple-test6
  (is (= 5 (partB/solve (common/parse-input  "#.###
.##.#
##.##
.#.#.
.##.#")))))

(deftest ^{:part :partB} simple-test7
  (is (= 196 (partB/solve (common/parse-input  "#######
#######
#######
#######
#######
#######
#######")))))