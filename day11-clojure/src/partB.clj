(ns partB
  (:require [clojure.string :as str]
             [common :as common]
             [clojure.set :as set]))

;; We want to reverse the functions, so that they report what input would have generated a requested value
;; If's are tricky because they theoretically split the space, so we will return a set of possible inputs
(defn parse-line
  [s]

  (defn rev-ranges
    [accpl accph revaccl revacch y op]
    (apply concat (let 
         [accpl-out (not (op accpl))
          accph-out (not (op accph))
          revaccl-in (op revaccl)
          revacch-in (op revacch)]
      [[revaccl revacch] [accpl accph] y]
      [(cond
        (and revaccl-in revacch-in) [(list revaccl revacch)] ;; The reversed range entirely meets the condition
        (and (not revaccl-in) revacch-in) [(list (inc y) revacch)] ;; since the bottom of the range doesn't meet then this must be > and the top portion from the break is reversed, but the bottom left un-reversed
        (and revaccl-in (not revacch-in)) [(list revaccl y)] ;; since the top doesn't meet then this is < logic as above, flipped
        ;; #spy/d (and (not revaccl-in) (not revacch-in)) [(list accpl accph)] ;; neither meets, so the entire range is passed
        ;; :else (throw (ex-info "Unknown interval matching" {:org [accpl accph] :reversed [revaccl revacch] :opchec [(op revaccl) (op revacch)]})) ;; Shouldn't happen, but that's fool's talk
      )
      (cond 
        (and accpl-out accph-out) [(list accpl accph)]
        (and (not accpl-out) accph-out) [(list y accph)]
        (and accpl-out (not accph-out)) [(list accpl y)]
      )]
    ))
  )

  ;; #spy/d s
  (condp re-find s
    #"acc = acc \+ (-?[0-9]+) if acc ([<>]) (-?[0-9]+)" :>> (fn [[_ x op y]] 
      (list (str "+ " x " " op " " y) (fn [[accpl accph]]
        (let [x (parse-long x)
              y (parse-long y)
              op (cond 
                  (= "<" op) #(< % y)
                  (= ">" op) #(> % y)
                )
              revaccl (- accpl x)
              revacch (- accph x)]
          (rev-ranges accpl accph revaccl revacch y op)
        )))
      )
    #"acc = acc \+ (-?[0-9]+)" :>> (fn [[_ x]] 
      (list (str "+ " x ) (fn [[accpl accph]]
        ;; #spy/d [accpl accph]
        (let [x (parse-long x)
              revaccl (- accpl x)
              revacch (- accph x)]
          [(list revaccl revacch)]
        )))
      )
    #"acc = (-?[0-9]+) - acc if acc ([<>]) (-?[0-9]+)" :>> (fn [[_ x op y]] 
      (list (str "- " x " " op " " y) (fn [[accpl accph]]
        (let [x (parse-long x)
              y (parse-long y)
              op (cond 
                  (= "<" op) #(< % y)
                  (= ">" op) #(> % y)
                )
              revacc1 (- x accpl)
              revacc2 (- x accph)]
          (rev-ranges accpl accph (min revacc1 revacc2) (max revacc1 revacc2) y op)
        )))
      )
    #"acc = (-?[0-9]+) - acc" :>> (fn [[_ x]] 
        (list (str "- " x) (fn [[accpl accph]]
          (let [x (parse-long x)
                  revacc1 (- x accpl)
                  revacc2 (- x accph)]
            [(list (min revacc1 revacc2) (max revacc1 revacc2))]
        )))
      )
    (throw (Exception. (str "Unknown input: " s))) ;; should never happen
  )
)

(defn solve
  [inst init]

  ;; #spy/d inst
  ;; #spy/d init
  (apply + (map (fn [[rl rh]] (- (inc rh) rl)) (reduce
    (fn [acc [is i]]
      #spy/d is
      #spy/p (count acc)
      ;; #spy/p acc
      (reduce (fn [acc [itl ith]]
        (if-let [[ll lh] (last acc)]
          (cond
            (and (<= itl lh) (<= ith lh))
                acc
            (and (<= itl (inc lh)) (<= itl (inc lh)))
              (conj (pop acc) (list ll ith))
            :else
              (conj acc (list itl ith))
          )
          (conj acc (list itl ith))
        )
      ) [] (into [] (sort-by first (apply concat (map i acc)))))
    ) [(list init init)] (reverse inst)
  )))
)

(defn main
  []
  (println (as-> "input/input.txt" v
      (slurp v)
      (common/parse-input v parse-line)
      (solve v 2026)))
)