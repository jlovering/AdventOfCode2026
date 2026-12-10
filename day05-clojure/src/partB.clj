(ns partB
  (:require [clojure.string :as str]
             [common :as common]))

(defn solve-internal
  [fm init-v]
  (let [cache (atom {})
        evald (atom #{})]

    (letfn [(rfunc [v]
        (if (contains? @evald v)
          #{}
          (do 
            (swap! evald conj v)
            (if-let [res (@cache v)]
              res
              (if (<= v 9999)
                (let [nres
                    (into #{v} cat
                      (for [f fm]
                        (rfunc (f v))
                      )
                    )]
                  (swap! cache assoc v nres)
                  nres
                )
                (do
                  (swap! cache assoc v #{})
                  #{}
                )
              )
            )
          )
        ))]
      (rfunc init-v)
    )
  )
)

(defn solve
  [s]
  (reduce + (solve-internal (common/parse-input s) 0))
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      str/trim
      solve))
)