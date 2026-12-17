(ns partA-test
  (:require [clojure.test :refer [deftest is]]
            partA))

(deftest ^{:part :partA} parser-test-1
  (is (= { :seed [\a \b \c \d \e] :start 59 :length 8} (common/parse-input 
"Seed: abcde
Password start: 60
Password length: 8"
))))

(deftest ^{:part :partA} simple-test-1
  (is (= "a" (partA/solve { :seed [\a \b \c \d \e] :start 5 :length 1})))
)

(deftest ^{:part :partA} simple-test-2
  (is (= "cb" (partA/solve { :seed [\a \b \c \d \e] :start 6 :length 2})))
)

(deftest ^{:part :partA} simple-test-3
  (is (= "edc" (partA/solve { :seed [\a \b \c \d \e] :start 8 :length 3})))
)

(deftest ^{:part :partA} simple-test-4
  (is (= "caed" (partA/solve { :seed [\a \b \c \d \e] :start 11 :length 4})))
)

(deftest ^{:part :partA} simple-test-5
  (is (= "ebcae" (partA/solve { :seed [\a \b \c \d \e] :start 15 :length 5})))
)

(deftest ^{:part :partA} simple-test-6
  (is (= "cdebca" (partA/solve { :seed [\a \b \c \d \e] :start 20 :length 6})))
)

(deftest ^{:part :partA} simple-test-7
  (is (= "accdebc" (partA/solve { :seed [\a \b \c \d \e] :start 26 :length 7})))
)

(deftest ^{:part :partA} simple-test-8
  (is (= "deaccdeb" (partA/solve { :seed [\a \b \c \d \e] :start 33 :length 8})))
)

(deftest ^{:part :partA} simple-test-9
  (is (= "bedeaccde" (partA/solve { :seed [\a \b \c \d \e] :start 41 :length 9})))
)

(deftest ^{:part :partA} simple-test-10
  (is (= "acbedeaccd" (partA/solve { :seed [\a \b \c \d \e] :start 50 :length 10})))
)

(deftest ^{:part :partA} simple-test-11
  (is (= "ceacbedeacc" (partA/solve { :seed [\a \b \c \d \e] :start 60 :length 11})))
)

(deftest ^{:part :partA} simple-test-1
  (is (= "dceacbed" (partA/solve { :seed [\a \b \c \d \e] :start 59 :length 8})))
)