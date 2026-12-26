(ns partB
  (:require [clojure.string :as str]
             [common :as common]
             [clojure.data.priority-map :refer [priority-map]]))

(defn +delta
  [node delta]
  (list (+ (first node) (first delta)) (+ (second node) (second delta)))
)

(defn solve-grid-internal
  [grid start end]

  ;; (common/draw-grid grid)
  
  (defn manhat-dist
    [node1 node2]
    (+(abs (- (first node2) (first node1))) (abs (- (second node2) (second node1))))
  )

  ;; A* it's an A*, it's a poorly written A* :P
  
  (let [visited (atom #{})
        start   start
        end     end]
    (loop [queue  (priority-map {
                    :current   start
                    :path      #{}
                  } (manhat-dist start end))]
      
      (if (empty? queue)
        (throw (Exception. "No solution on single grid"))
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
                                :when (and (contains? grid cand) (not (contains? @visited cand)) (not= (grid cand) :wall))]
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

(def solve-grid (memoize solve-grid-internal))

(defn solve-mgrid
  [mgrid]

  ;; In this version we have to simultaneously solve all the grids.

  (def delta-map {
    '(-1,0) :left 
    '(1,0) :right 
    '(0,-1) :up 
    '(0,1) :down
    })

  ;; If this delta is valid for we return it, or we don't take the step
  (defn gen-cand
    [n d]
    (let [cand (+delta n d)]
      (if (and (contains? mgrid cand) (not= (mgrid cand) :wall))
        cand
        n
      )
    )
  )

  (let [grids (common/split-multi mgrid)]
    (defn sol-distance
      [currents ends steps]

      ;; #spy/d currents
      ;; #spy/d ends

      (+ (apply max (map solve-grid grids currents ends)) steps) ;; This assumes that currents and ends are ordinally related.
    )

    (common/draw-grid mgrid)
    ;; A* it's an A*, it's a poorly written A* :P
    
    (let [visited (atom #{})
          starts   (into [] (for [grid grids
                                [k v] grid :when (= v :robot)] k)) ;; These need to be vectors and order is maintained for comparability. This means we have to decompose to the grids so that starts and ends are from the same grid
          ends     (into [] (for [grid grids
                                [k v] grid :when (= v :shelter)] k))]
      (loop [queue  (priority-map {
                      :currents   starts
                      :steps      []
                    } (sol-distance starts ends 0))]
        
        (if (empty? queue)
          (throw (Exception. "No solution"))
          (let [[cstate cost]   (peek queue)
                currents     (cstate :currents)
                steps        (cstate :steps)]
            ;; #spy/d cstate
            ;; #spy/d cost
            ;; #spy/d (count steps)
            ;; #spy/d @visited
            (swap! visited conj currents)
            (if (= currents ends)
              (count steps)
              (let [
                  nstates (for [dir ['(-1 0) '(1 0) '(0 -1) '(0 1)]
                                :let [cands (into [] (map #(gen-cand % dir) currents))]
                                :when (not (contains? @visited cands))]
                    [{:currents cands :steps (conj steps (delta-map dir))} (sol-distance cands ends (inc (count steps)))]
                  )
                ]
                ;; #spy/d nstates
                (recur (into (pop queue) nstates))
              )
            )
          )
        )
      )
    )
  )
)

(defn solve
  [all-grids]

  (reduce * (for [mgrid-set all-grids] (solve-mgrid mgrid-set)))
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      common/parse-input
      solve))
)