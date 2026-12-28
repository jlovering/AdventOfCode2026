(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} parse-test-add
  (is (= (+ 2026 48) ((partA/parse-line "acc = acc + 48") 2026)))
)

(deftest ^{:part :partA} parse-test-addneg
  (is (= (+ 2026 -48) ((partA/parse-line "acc = acc + -48") 2026)))
)

(deftest ^{:part :partA} parse-test-add-con-false1
  (is (= 2026 ((partA/parse-line "acc = acc + 48 if acc < 1000") 2026)))
)

(deftest ^{:part :partA} parse-test-add-con-false2
  (is (= 2026 ((partA/parse-line "acc = acc + 48 if acc > 3000") 2026)))
)

(deftest ^{:part :partA} parse-test-add-con-true
  (is (= (+ 2026 48) ((partA/parse-line "acc = acc + 48 if acc < 3000") 2026)))
)

(deftest ^{:part :partA} parse-test-add-con-true2
  (is (= (+ 2026 48) ((partA/parse-line "acc = acc + 48 if acc > 1000") 2026)))
)

(deftest ^{:part :partA} parse-test-sub
  (is (= (- 48 2026) ((partA/parse-line "acc = 48 - acc") 2026)))
)

(deftest ^{:part :partA} parse-test-subneg
  (is (= (- -48 2026) ((partA/parse-line "acc = -48 - acc") 2026)))
)

(deftest ^{:part :partA} parse-test-sub-con-false
  (is (= 2026 ((partA/parse-line "acc = 48 - acc if acc < 1000") 2026)))
)

(deftest ^{:part :partA} parse-test-sub-con-false2
  (is (= 2026 ((partA/parse-line "acc = 48 - acc if acc > 3000") 2026)))
)

(deftest ^{:part :partA} parse-test-sub-con-true
  (is (= (- 48 2026) ((partA/parse-line "acc = 48 - acc if acc < 3000") 2026)))
)

(deftest ^{:part :partA} parse-test-sub-con-true2
  (is (= (- 48 2026) ((partA/parse-line "acc = 48 - acc if acc > 1000") 2026)))
)

(deftest ^{:part :partA} simple-test1
  (is (= (+ 2026 48) (partA/solve (common/parse-input "acc = acc + 48" partA/parse-line) 2026)))
)

(deftest ^{:part :partA} simple-test2
  (is (= (+ 2026 48 52) (partA/solve (common/parse-input 
"acc = acc + 48
acc = acc + 52" partA/parse-line) 2026)))
)

(deftest ^{:part :partA} simple-test3
  (is (= 3545 (partA/solve (common/parse-input 
"acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359" partA/parse-line) 2026)))
)