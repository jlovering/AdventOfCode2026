(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} parser-test1
  (is (= {7 #{8}} (common/parse-line "7-8"))))

(deftest ^{:part :partA} parser-test2
  (is (= {6 #{9 8}} (common/parse-line "6-9,8"))))

(deftest ^{:part :partA} parser-test3
  (is (= {1 #{4 6}} (common/parse-line "1-4,6"))))

(deftest ^{:part :partA} parser-test4
  (is (= {5 #{7 6 2}} (common/parse-line "5-7,6,2"))))

(deftest ^{:part :partA} parser-test5
  (is (= {9 #{2 4}} (common/parse-line "9-2,4"))))

(deftest ^{:part :partA} parser-test6
  (is (= {3 #{1}} (common/parse-line "3-1"))))

(deftest ^{:part :partA} parser-test7
  (is (= {8 #{3}} (common/parse-line "8-3"))))

(deftest ^{:part :partA} multi-parser-test1
  (is (= {
      7 #{8}
      6 #{9 8}
      1 #{4 6}
      5 #{7 6 2}
      9 #{2 4}
      3 #{1}
      8 #{3}
    } 
  (common/parse-input "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"))))

(deftest ^{:part :partA} hydrate-test1
  (is (= {
      7 #{5 8}
      5 #{7}
      8 #{7}
    } (common/fully-hydrate 
      {
        7 #{8}
        5 #{7}
      })
  ))
)

(deftest ^{:part :partA} unique-test1
  (let [checked (partA/conj-checked {} (partA/finger-print-grid {'(0 0) 1 '(1 0) 2}))]
    (is (=  false (partA/unique-grid 
        checked
        (partA/finger-print-grid {'(0 0) 1 '(1 0) 2})
      )
    ))
  )
)

(deftest ^{:part :partA} unique-test2
  (is (=  false (partA/unique-grid 
      {(list (list 2 1) (list 1 0)) #{(list :q2 :q1)}} 
      (list (list (list 2 1) (list 1 0)) (list :q2 :q1))
    )
  ))
)

(deftest ^{:part :partA} unique-test3 ;; rotated
  (is (=  false (partA/unique-grid 
      {(list (list 2 1) (list 1 0)) #{(list :q2 :q1)}} 
      (list (list (list 2 1) (list 1 0)) (list :q3 :q2))
    )
  ))
)

(deftest ^{:part :partA} unique-test4 ;; rotated more
  (is (=  false (partA/unique-grid 
      {(list (list 2 1) (list 1 0)) #{(list :q2 :q1)}} 
      (list (list (list 2 1) (list 1 0)) (list :q4 :q3))
    )
  ))
)

(deftest ^{:part :partA} unique-test5 ;; rotated more
  (is (=  false (partA/unique-grid 
      {(list (list 2 1) (list 1 0)) #{(list :q2 :q1)}} 
      (list (list (list 2 1) (list 1 0)) (list :q1 :q4))
    )
  ))
)

(deftest ^{:part :partA} unique-test6 ;; rotated more
  (is (=  false (partA/unique-grid 
      {(list (list 2 1) (list 1 0)) #{(list :q2 :q1)}} 
      (list (list (list 2 1) (list 1 0)) (list :q2 :q1))
    )
  ))
)

(deftest ^{:part :partA} unique-test8 ;; different rotations
  (is (=  true (partA/unique-grid 
      {(list (list 2 1) (list 1 0)) #{(list :q2 :q1)}} 
      (list (list (list 2 1) (list 1 0)) (list :q1 :q3))
    )
  ))
)

(deftest ^{:part :partA} example-test1
  (is (= 6 (partA/solve "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"))))