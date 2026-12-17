(ns partB-test
  (:require [clojure.test :refer [deftest is]]
            partB))

(deftest ^{:part :partB} simple-test1
  (is (= '([3 3]) (partB/linear-solver {
    "a" (list {:type :concrete :coord (list 0 0)})
    "b" (list {:type :concrete :coord (list 2 2)})
    "c" (list {:type :relative :rel {:source "a" :offset (list 1 1)}})
    "d" (list {:type :relative :rel {:source "b" :offset (list 3 3)}})
    "e" (list {:type :interpolate :inter {:a "c" :b "d"}})
    } "e"))))

  (deftest ^{:part :partB} simple-test2
  (is (= '([2 2]) (partB/linear-solver {
    "a" (list {:type :concrete :coord (list 1 1)})
    "b" (list {:type :concrete :coord (list 2 2)})
    "c" (list {:type :relative :rel {:source "a" :offset (list -1 -1)}})
    "d" (list {:type :relative :rel {:source "b" :offset (list 2 2)}})
    "e" (list {:type :interpolate :inter {:a "c" :b "d"}})
    } "e"))))