(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} parser-test1
  (is (= {
   (list 0 0) :wall,
   (list 0 1) :wall,
   (list 0 2) :wall,
   (list 0 3) :wall,
   (list 0 4) :wall,
   (list 0 5) :wall,
   (list 0 6) :wall,
   (list 1 0) :wall,
   (list 1 1) :robot,
   (list 1 2) :path,
   (list 1 3) :path,
   (list 1 4) :path,
   (list 1 5) :path,
   (list 1 6) :wall,
   (list 2 0) :wall,
   (list 2 1) :wall,
   (list 2 2) :wall,
   (list 2 3) :path,
   (list 2 4) :wall,
   (list 2 5) :path,
   (list 2 6) :wall,
   (list 3 0) :wall,
   (list 3 1) :path,
   (list 3 2) :path,
   (list 3 3) :path,
   (list 3 4) :wall,
   (list 3 5) :path,
   (list 3 6) :wall,
   (list 4 0) :wall,
   (list 4 1) :path,
   (list 4 2) :wall,
   (list 4 3) :wall,
   (list 4 4) :wall,
   (list 4 5) :path,
   (list 4 6) :wall,
   (list 5 0) :wall,
   (list 5 1) :path,
   (list 5 2) :path,
   (list 5 3) :path,
   (list 5 4) :wall,
   (list 5 5) :shelter,
   (list 5 6) :wall,
   (list 6 0) :wall,
   (list 6 1) :wall,
   (list 6 2) :wall,
   (list 6 3) :wall,
   (list 6 4) :wall,
   (list 6 5) :wall,
   (list 6 6) :wall} (common/draw-grid (first (common/split-multi (first (common/parse-input 
"###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################"))))))))

(deftest ^{:part :partA} simple-test1
  (is (= 28 (partA/solve-mgrid (common/split-multi (first (common/parse-input 
"###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################")))))))

(deftest ^{:part :partA} simple-test2
  (is (= 36 (partA/solve-mgrid (common/split-multi (first (common/parse-input 
"#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################")))))))

(deftest ^{:part :partA} simple-test3
  (is (= 48 (partA/solve-mgrid (common/split-multi (first (common/parse-input 
"#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################")))))))

(deftest ^{:part :partA} compound-test1
  (is (= (* 28 36 48) (partA/solve (common/parse-input 
"###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################")))))