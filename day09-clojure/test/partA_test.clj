(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} parse-test1
  (is (= {
            (list 0 0) :unset,
            (list 1 0) :unset,  
            (list 2 0) :unset,
            (list 3 0) :obs,
            (list 4 0) :unset,
            (list 5 0) :unset, 
            (list 0 1) :unset, 
            (list 1 1) :unset,
            (list 2 1) :unset,
            (list 3 1) :unset,
            (list 4 1) :unset, 
            (list 5 1) :unset,
          }
  (common/parse-input "...#..
......"))))

(deftest ^{:part :partA} parse-test2
  (is (= {
            (list 0 0) :unset,
            (list 1 0) :obs,  
            (list 2 0) :unset,
            (list 3 0) :obs,
            (list 4 0) :unset,
            (list 5 0) :obs, 
            (list 0 1) :obs, 
            (list 1 1) :unset,
            (list 2 1) :obs,
            (list 3 1) :unset,
            (list 4 1) :obs, 
            (list 5 1) :unset,
        }
  (common/parse-input ".#.#.#
#.#.#."))))

;; (deftest ^{:part :partA} mini-test1
;;   (is (= {
;;             (list 0 0) :F,
;;             (list 1 0) :-,  
;;             (list 2 0) :7,
;;             (list 3 0) :obs,
;;             (list 4 0) :F,
;;             (list 5 0) :7, 
;;             (list 0 1) :L, 
;;             (list 1 1) :-,
;;             (list 2 1) :J,
;;             (list 3 1) :unset,
;;             (list 4 1) :L, 
;;             (list 5 1) :J,
;;           }
;;   (common/draw-grid (partA/solve-grid (common/parse-input "...#..
;; ......")))))
;; )

;; (deftest ^{:part :partA} sample-test1
;;   (is (= {
;;             (list 0 0) :F,
;;             (list 1 0) :-,  
;;             (list 2 0) :7,
;;             (list 3 0) :obs,
;;             (list 4 0) :F,
;;             (list 5 0) :7, 
;;             (list 0 1) :L, 
;;             (list 1 1) :unset,
;;             (list 2 1) :unset,
;;             (list 3 1) :unset,
;;             (list 4 1) :unset,
;;             (list 5 1) :unset,
;;             (list 0 2) :F,
;;             (list 1 2) :unset,
;;             (list 2 2) :unset,
;;             (list 3 2) :J,
;;             (list 4 2) :F,
;;             (list 5 2) :unset,
;;             (list 0 3) :L,
;;             (list 1 3) :unset,
;;             (list 2 3) :unset,
;;             (list 3 3) :7,
;;             (list 4 3) :unset,
;;             (list 5 3) :unset,
;;             (list 0 4) :F,
;;             (list 1 4) :unset,
;;             (list 2 4) :unset,
;;             (list 3 4) :unset,
;;             (list 4 4) :unset,
;;             (list 5 4) :unset,
;;             (list 0 5) :L,
;;             (list 1 5) :-,
;;             (list 2 5) :J,
;;             (list 3 5) :obs,
;;             (list 4 5) :L,
;;             (list 5 5) :J,
;;           }
;;   (common/draw-grid (partA/solve-grid (common/parse-input
;; "...#..
;; ......
;; F...F.
;; L..7..
;; ......
;; ...#..")))))
;; )

(deftest ^{:part :partA} sample-test1
  (is (=
  (common/draw-grid (partA/solve-grid (common/parse-input
"...#..
......
F...F.
L..7..
......
...#..")))
(common/parse-input
"F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ")
))
)

(deftest ^{:part :partA} sample-test2
  (is (=
  (common/draw-grid (partA/solve-grid (common/parse-input
"..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........")))
(common/parse-input
"F7F-.....7
|||F..|L..
..||FJL-..
...LJF-..J
L..7#L..-7
F..JF-.F7|
|F7#L..|||
|||F...JLJ
||||..---7
LJLJL----J")
))
)


(deftest ^{:part :partA} sample-test-sum1
  (is (= 290521
  (partA/compute-grid-cost (partA/solve-grid (common/parse-input 
"...#..
......
F...F.
L..7..
......
...#..")))))
)

(deftest ^{:part :partA} sample-test-sum2
  (is (= 50104
  (partA/compute-grid-cost (common/parse-input 
"F-7
|#|
L-J"))))
)

(deftest ^{:part :partA} sample-test-sum3
  (is (= 1853455
  (partA/compute-grid-cost (partA/solve-grid (common/parse-input 
"..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........")))))
)