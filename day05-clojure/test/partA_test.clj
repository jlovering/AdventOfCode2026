(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} parse-test1
  (is (= 3 ((first (common/parse-input "[3]")) 0)))
)

(deftest ^{:part :partA} parse-test2
  (is (= 33 ((first (common/parse-input "[3]")) 3)))
)

(deftest ^{:part :partA} parse-test3
  (is (= 0 ((first (common/parse-input "[*11]")) 0)))
)

(deftest ^{:part :partA} parse-test4
  (is (= 1353 ((first (common/parse-input "[*11]")) 123)))
)

(deftest ^{:part :partA} parse-test5
  (is (= 16 ((first (common/parse-input "[/7]")) 118)))
)

(deftest ^{:part :partA} parse-test6
  (is (= 2 ((first (common/parse-input "[/7]")) 16)))
)

(deftest ^{:part :partA} parse-test7
  (is (= 808 ((first (common/parse-input "[1->8]")) 101)))
)

(deftest ^{:part :partA} parse-test8
  (is (= 8 ((first (common/parse-input "[0->8]")) 0)))
)

(deftest ^{:part :partA} parse-test9
  (is (= 173 ((first (common/parse-input "[oct]")) 123)))
)

(deftest ^{:part :partA} parse-test10
  (is (= 255 ((first (common/parse-input "[oct]")) 173)))
)

(deftest ^{:part :partA} parse-test11
  (is (= 2 ((first (common/parse-input "[bksp]")) 26)))
)

(deftest ^{:part :partA} parse-test12
  (is (= 0 ((first (common/parse-input "[bksp]")) 2)))
)

(deftest ^{:part :partA} parse-test13
  (is (= 0 ((first (common/parse-input "[bksp]")) 0)))
)

(deftest ^{:part :partA} simple-test1
  (is (= 4268 (partA/solve "[9] [*9] [/2] [1->9] [oct] [bksp]"))))