(ns partA
  (:require [clojure.string :as str]
            [common :as common]
            [clojure.data.priority-map :refer [priority-map]]))

(defn solve-grid
  [grid]

  ;; (common/draw-grid grid)
  
  (defn manhat-dist
    [node1 node2]
    (+(abs (- (first node2) (first node1))) (abs (- (second node2) (second node1))))
  )

  (defn +delta
    [node delta]
    (list (+ (first node) (first delta)) (+ (second node) (second delta)))
  )

  ;; A* it's an A*, it's a poorly written A* :P
  
  (let [visited (atom #{})
        start   (first (for [[k v] grid :when (= v :robot)] k))
        end     (first (for [[k v] grid :when (= v :shelter)] k))]
    (loop [queue  (priority-map {
                    :current   start
                    :path      #{}
                  } (manhat-dist start end))]
      
      (if (empty? queue)
        (throw "No solution")
        (let [[cstate _]  (peek queue)
              current     (cstate :current)
              path        (cstate :path)]
          ;; #spy/d current
          ;; #spy/d path
          ;; #spy/d @visited
          (swap! visited conj current)
          (if (= current end)
            (count path)
            (let [
                  nstates (for [dir ['(-1 0) '(1 0) '(0 -1) '(0 1)]
                                :let [cand (+delta current dir)]
                                :when (and (contains? grid cand) (not (contains? @visited cand)) (or (= (grid cand) :path) (= (grid cand) :shelter)))]
                    [{:current cand :path (conj path current)} (+ (inc (count path)) (manhat-dist cand end))]
                    )]
              ;; #spy/d nstates
              (recur (into (pop queue) nstates))
            )
          )
        )
      )
    )
  )
)

(defn solve-mgrid
  [mgrid]

  (reduce + (for [grid mgrid] (solve-grid grid)))
)

(defn solve
  [all-grids]

  (reduce * (for [mgrid-set all-grids :let [mgrid (common/split-multi mgrid-set)]] (solve-mgrid mgrid)))
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      common/parse-input
      solve))
)