(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} simple-test1
  (is (= 1 (partA/solve (common/parse-input  "#...#
.....
.....
.....
#...#")))))

(deftest ^{:part :partA} simple-test2
  (is (= 1 (partA/solve (common/parse-input  ".#..#
.....
.....
.#..#
.....")))))

(deftest ^{:part :partA} simple-test3
  (is (= 1 (partA/solve (common/parse-input  ".#..#
.....
.....
.#..#
.....")))))

(deftest ^{:part :partA} simple-test4
  (is (= 1 (partA/solve (common/parse-input  "#.###
.##.#
##.##
.#.#.
.##.#")))))

(deftest ^{:part :partA} simple-test5
  (is (= 2 (partA/solve (common/parse-input  "#..#
.##.
.##.
#..#")))))

(deftest ^{:part :partA} simple-test6
  (is (= 2 (partA/solve (common/parse-input  "#...#
.....
..#.#
.....
#.#.#")))))

(deftest ^{:part :partA} simple-test7
  (is (= 2 (partA/solve (common/parse-input  "#...#..
.......
..#...#
.......
#...#..
.......
..#...#")))))

(deftest ^{:part :partA} simple-test7
  (is (= 2 (partA/solve (common/parse-input  ".##..
.##.#
.....
#.##.
..##.")))))

(deftest ^{:part :partA} simple-test8
  (is (= 5 (partA/solve (common/parse-input  "#.#.#
.....
#.#.#
.....
#.#.#")))))

(deftest ^{:part :partA} simple-test9
  (is (= 30 (partA/solve (common/parse-input  "#####
#####
#####
#####
#####")))))