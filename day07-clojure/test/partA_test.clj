(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} parser-test-concrete1
  (is (= {"X" (list {:type :concrete :coord (list 123 456)})} 
        (common/parse-line "X is at 123,456"))))

(deftest ^{:part :partA} parser-test-concrete2
  (is (= {"A" (list {:type :concrete :coord (list 10606 13707)})} 
        (common/parse-line "A is at 10606,13707"))))

(deftest ^{:part :partA} parser-test-relative1
  (is (= {"Y" (list {:type :relative :rel {:source "X" :offset (list -2 8)}})} 
        (common/parse-line "Y is -2,+8 from X"))))

(deftest ^{:part :partA} parser-test-relative2
  (is (= {"B" (list {:type :relative :rel {:source "A" :offset (list 17 -161)}})} 
        (common/parse-line "B is +17,-161 from A"))))

(deftest ^{:part :partA} parser-test-relative3
  (is (= {"C" (list {:type :relative :rel {:source "D" :offset (list -91 60)}})} 
        (common/parse-line "C is -91,+60 from D"))))

(deftest ^{:part :partA} parser-test-relative4
  (is (= {"G" (list {:type :relative :rel {:source "H" :offset (list 0 0)}})} 
        (common/parse-line "G is +0,-0 from H"))))

(deftest ^{:part :partA} parser-test-interpolate1
  (is (= {"Z" (list {:type :interpolate :inter {:a "X" :b "Y"}})} 
        (common/parse-line "Z is between X and Y"))))

(deftest ^{:part :partA} parser-test-interpolate2
  (is (= {"D" (list {:type :interpolate :inter {:a "E" :b "B"} })} 
        (common/parse-line "D is between E and B"))))

(deftest ^{:part :partA} parser-test-interpolate3
  (is (= {"SHOVEL" (list {:type :interpolate :inter {:a "F" :b "C"}})} 
        (common/parse-line "SHOVEL is between F and C"))))

(deftest ^{:part :partA} parser-test1
  (is (= {
        "A" (list {:type :concrete :coord (list 10606 13707)})
        "B" (list {:type :relative :rel {:source "A" :offset (list 17 -161)}})
        "C" (list {:type :relative :rel {:source "D" :offset (list -91 60)}})
        "E" (list {:type :concrete :coord (list 10379 13888)})
        "G" (list {:type :relative :rel {:source "H" :offset (list 0 0)}})
        "SHOVEL" (list {:type :interpolate :inter {:a "F" :b "C"}})
        "F" (list {:type :concrete :coord (list 9960 13817)})
        "D" (list {:type :interpolate :inter {:a "E" :b "B"}})
        }
        (common/parse-input "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"))))

(deftest ^{:part :partA} test-relative1
  (is (= (list (+ 10606 17) (- 13707 161))
        (partA/equation-builder 
          (common/parse-input "A is at 10606,13707
B is +17,-161 from A")
          "B")
  ))
)

(deftest ^{:part :partA} test-interpolate1
  (is (= (list 2 2)
        (partA/equation-builder 
          (common/parse-input "A is at 1,1
B is at 3,3
C is between A and B")
          "C")
  ))
)

(deftest ^{:part :partA} simple-test1
  (is (= (list 10185 13797)
        (partA/solve "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"))))