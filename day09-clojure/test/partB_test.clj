(ns partB-test
  (:require [clojure.test :refer [deftest is]]
            partB))

(deftest ^{:part :partB} sample-test1
  (is (=
  (common/draw-grid 
  (partB/solve-grid-cycle (common/parse-input
"F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ")))
(common/parse-input
"F-7#F7
L7|FJ|
FJLJFJ
L7F7L7
FJ|L7|
L-J#LJ")
))
)

;; 0 6 0 6
;; . 0 1 2 3 4 5
;; 0 F - 7 # F 7
;; 1 L . . . . .
;; 2 F . . J F .
;; 3 L . . 7 . .
;; 4 F . . . . .
;; 5 L - J # L J

;; 0 6 0 6
;; . 0 1 2 3 4 5
;; 0 F - 7 # F 7
;; 1 L 7 | F J |
;; 2 F J L J F J
;; 3 L 7 F 7 L 7
;; 4 F J | L 7 |
;; 5 L - J # L J

(deftest ^{:part :partB} sample-test2
  (is (=
  (common/draw-grid 
  (partB/solve-grid-cycle (common/parse-input
"F7F-.....7
|||F..|L..
..||FJL-..
...LJF-..J
L..7#L..-7
F..JF-.F7|
|F7#L..|||
|||F...JLJ
||||..---7
LJLJL----J")))
(common/parse-input
"F7F-7F7F-7
|||FJ||L7|
||||FJL-J|
|LJLJF---J
L--7#L---7
F--JF-7F7|
|F7#L7||||
|||F7|LJLJ
|||||L---7
LJLJL----J")
))
)

;; . 0 1 2 3 4 5 6 7 8 9
;; 0 F 7 F - 7 F 7 F - 7
;; 1 | | | F J | | L 7 |
;; 2 | | | | F J L - J |
;; 3 | L J L J F - - - J
;; 4 L - - 7 # L - - - 7
;; 5 F - - J F - 7 F 7 |
;; 6 | F 7 # L 7 | | | |
;; 7 | | | F 7 | L J L J
;; 8 | | | | | L - - - 7
;; 9 L J L J L - - - - J