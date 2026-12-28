(ns partB-test
  (:require [clojure.test :refer [deftest is]]
            partB
            partA
            [clojure.set :as set]))

(defn forward-test?
  [srcints [destl desth] s]

  ;; #spy/d [destl desth]

  (let [p1fn (partA/parse-line s)]
  ;;   (every? 
  ;;     (fn [[l h]]
  ;;       ;; #spy/d [l h]
  ;;       (every? true? (for [v (range l (inc h))]
  ;;         (<= destl (p1fn v) desth)
  ;;       ))
  ;;     ) srcints
  ;;   )
    #spy/d srcints
    #spy/d [destl desth]
    (= 0 (count #spy/d (set/difference
      (into #{} (range destl (inc desth)))
      (into #{} (flatten (for [[l h] srcints]
        (for [v (range l (inc h))]
          (p1fn v)
        )
      )))
    )))
  )
)

(defmacro check-forward [line low high]
  `(let [interval# (list ~low ~high)
         srcints# ((second (partB/parse-line ~line)) interval#)]
     (is (forward-test? srcints# interval# ~line))))

(deftest ^{:part :partB} parse-test-add1
  (check-forward "acc = acc + 48" 2000 2050)
)

(deftest ^{:part :partB} parse-test-add-con1
  (check-forward "acc = acc + 2000 if acc < 2384" 2380 2388)
)

(deftest ^{:part :partB} parse-test-add-con2
  (check-forward "acc = acc + -2000 if acc > 2384" 2380 2388)
)

(deftest ^{:part :partB} parse-test-sub
  (check-forward "acc = 48 - acc" 2000 2050)
)

(deftest ^{:part :partB} parse-test-sub1
  (check-forward "acc = 3000 - acc" 2000 2050)
)

(deftest ^{:part :partB} parse-test-sub-con1
  (check-forward "acc = 2500 - acc if acc < 2385" 2380 2388)
)

(deftest ^{:part :partB} parse-test-sub-con2
  (check-forward "acc = 5000 - acc if acc > 2385" 2380 2388)
)

;; (deftest ^{:part :partB} poc-test1
;;   (is (= 2026 (partA/solve (common/parse-input 
;; "acc = acc + 48 if acc < 460
;; acc = 1538 - acc
;; acc = 2109 - acc if acc > 1055
;; acc = acc + 513
;; acc = acc + -8 if acc > 1554
;; acc = 3937 - acc
;; acc = 4773 - acc if acc > 2385
;; acc = acc + 1 if acc > 2380
;; acc = 4765 - acc if acc < 2382
;; acc = acc + -1 if acc < 2384
;; acc = 4769 - acc if acc < 2385
;; acc = acc + -359" partA/parse-line) 460)))
;; )

(deftest ^{:part :partB} ex-test1
  (is (= 40 (partB/solve (common/parse-input 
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
acc = acc + -359" partB/parse-line) 2026)))
)