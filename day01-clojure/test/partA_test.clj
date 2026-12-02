(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} simple-test1
  (is (= 186276 (partA/solve [57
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

