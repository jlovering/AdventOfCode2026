(ns partB-test
  (:require [clojure.test :refer [deftest is]]
            partB))

(deftest ^{:part :partB} simple-test1
    (is (= 193050 (partB/solve [57
                                 57
                                 55
                                 57
                                 76
                                 78
                                 57
                                 45
                                 43
                                 78
                                 43
                                 76
                                 43
                                 78
                                 57
                                 45
                                 57
                                 76
                                 43
                                 43
                                 76]))))