(ns partA
  (:require [clojure.string :as str]
            [common :as common]))

(defn solve-internal
  [fm init-n init-v]
  (let [cache (atom {})]

    (letfn [(rfunc [n v]
      (if-let [res (@cache [n v])]
        res
        (if (> n 0)
          (let [nres
              (into #{v} cat
                (for [f fm]
                  (rfunc (dec n) (f v))
                )
              )]
            (swap! cache assoc [n v] nres)
            nres
          )
          (do
            (swap! cache assoc [n v] #{v})
            #{v}
          )
        )
      ))]

      (rfunc init-n init-v)
    )
  )
)

(defn solve
  [s]
  (reduce + (solve-internal (common/parse-input s) 3 0))
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      str/trim
      solve))
)