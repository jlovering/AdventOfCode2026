(ns partA
  (:require [clojure.string :as str]
            [common :as common]
            [clojure.math.combinatorics :as combo]
            [clojure.data.priority-map :refer [priority-map]]
            [clj-async-profiler.core :as prof]))


(defn zip-combinations-internal
  [s1 s2]
  ;; #spy/d [s1 s2]
  (cond 
    (= (count s1) (count s2))
      (let [combos (combo/permutations (seq s2))]
        (map #(map vector % s1) combos))
    (< (count s1) (count s2))  
      (let [combos (combo/permuted-combinations (seq s2) (count s1))]
        (map #(map vector % s1) combos))
    :else (throw (ex-info "Can't compute required permutations" {:s1 s1 :s2 s2}))
  )
)

(def zip-combinations (memoize zip-combinations-internal))

(defn check-square?
  [grid]
  (let [xmax (inc (apply max (map first (keys grid))))
        xmin (apply min (map first (keys grid)))
        ymax (inc (apply max (map second (keys grid))))
        ymin (apply min (map second (keys grid)))]
    (= (- xmax xmin) (- ymax ymin))
  )
)

(defn min-square?
  [grid]
  (let [xmax (inc (apply max (map first (keys grid))))
        xmin (apply min (map first (keys grid)))
        xspan (- xmax xmin)
        minsquare (long (Math/ceil (Math/sqrt (count (keys grid)))))
        ]
    (and (check-square? grid) (= xspan minsquare))
  )
)

(defn squarea
  [grid]
  (let [xmax (inc (apply max (map first (keys grid))))
        xmin (apply min (map first (keys grid)))
        ymax (inc (apply max (map second (keys grid))))
        ymin (apply min (map second (keys grid)))
        xspan (- xmax xmin)
        yspan (- ymax ymin)]
      (int (* xspan yspan))
  )
)

(defn square-center
  [grid]
  (let [xmax (apply max (map first (keys grid)))
        xmin (apply min (map first (keys grid)))
        ymax (apply max (map second (keys grid)))
        ymin (apply min (map second (keys grid)))]
      (list (int (/ (+ xmax xmin) 2)) (int (/ (+ ymax ymin) 2)))
  )
)

(defn get-grid-location
  [grid p]
  (some (fn [[k v]] (when (= p v) k)) grid)
)

(defn grid-contains?
  [grid p]
  (some #(= p %) (vals grid))
)

(defn find-corner
  [adjmap]
  (some (fn [[k v]] (when (= (count v) 2) k)) adjmap)
)

(defn manhat-dist
  [p1 p2]
  ;; #spy/d [p1 p2]
  (+ (abs (- (first p2) (first p1))) (abs (- (second p2) (second p1))))
)

(defn quad-dir
  [p1 p2]
  (let [p1x (first p1)
        p1y (second p1)
        p2x (first p2)
        p2y (second p2)]
    (cond
      (and (<= p1x p2x) (<= p1y p2y)) :q1
      (and (<= p1x p2x) (> p1y p2y)) :q2
      (and (> p1x p2x) (> p1y p2y)) :q3
      (and (> p1x p2x) (<= p1y p2y)) :q4
    )
  )
)

(def quad-rots-lookup {
  :q1 {:q1 0 :q2 1 :q3 2 :q4 3}
  :q2 {:q1 3 :q2 0 :q3 1 :q4 2}
  :q3 {:q1 2 :q2 3 :q3 0 :q4 1}
  :q4 {:q1 1 :q2 2 :q3 3 :q4 4}
})

(defn quad-rots
  [quad1 quad2]
  ;; #spy/d [quad1 quad2]
  (get (get quad-rots-lookup quad1) quad2)
)

(defn finger-print-grid
  [grid]
  (let [center (square-center grid)]
    (reduce (fn [[acck accv] [k v]] (list (conj acck k) (conj accv v))) '() (for [[p k] grid]
      (list (list k (manhat-dist center p)) (quad-dir center p))
    ))
  )
)

(defn conj-checked
  [checked [fpk fpr]]
  ;; #spy/p [checked fpk fpr]
  (if (contains? checked fpk)
    (assoc checked fpk (conj (get checked fpk) fpr))
    (assoc checked fpk #{fpr})
  )
)

(defn unique-grid
  [checked [fpk fpr]]

  ;; #spy/p [checked fpk fpr]
  (if (contains? checked fpk)
    (every? true? (for [rotcand (get checked fpk)]
        (do
        (cond
          (not= (count rotcand) (count fpr)) true
          (and (not= rotcand fpr) (apply not= (map quad-rots rotcand fpr))) true
          :else false
        )
        )
      )
    )
    true
  )
)

;; Starting from an arbitrary point, we will place that point at (0,0)
;; We then place the neighbours around that point arbitrarily
;; Internally, when placing a point we consider if that point is already placed, if so then
;; any placement must be exactly the same or this is a failed solution

(def sentinal-print 5)

(defn bfs-populate-orig 
  [adjmap start]

  (loop [queue  (priority-map  
                  { :last       #{start}
                    :remaining  (disj (into #{} (keys adjmap)) start)
                    :grid       {'(0, 0) start}
                  } 0)
          checked     {}
          iterations  0
          bestsol     (count adjmap)
         ]
    (if (empty? queue) 
      (throw "No solution")
      (let [[currentstate _] (peek queue)
        last (get currentstate :last)
        remaining (get currentstate :remaining)
        grid (get currentstate :grid)]

        ;; (println currentstate)
        ;; (println checked)
        (if (= (mod iterations sentinal-print) 0) (printf "%6d iteration, best solution %d, %d points on boundary\n" iterations bestsol (count last)))
        ;; (if (and (> iterations 0) (= (mod iterations 60) 0)) (throw "ebreak"))
        (flush)

        (cond 
          (and (empty? remaining) (min-square? grid)) grid
          (and (empty? remaining) (not (min-square? grid))) (recur (pop queue) checked (inc iterations) (count remaining))
          :else
          (let [newstates (remove (fn [se] (some #(nil? (second %)) se)) (map #(apply merge-with (fn [a b] (if (= a b) a nil)) %) (apply combo/cartesian-product (for [l last]
            (remove nil? (for [n (zip-combinations (disj (get adjmap l) l) #{'(1 0) '(-1 0) '(0 1) '(0 -1)})]
              (let [newps (for [[p k] n]
                    (let [np (list (+ (first (get-grid-location grid l)) (first p)) (+ (second (get-grid-location grid l)) (second p)))]
                      ;; #spy/p [l np k]
                      (cond 
                        (and (contains? grid np) (not= (get grid np) k)) nil ;; Not valid if the grid square is occupied and not by this node
                        (and (grid-contains? grid k) (not= (get-grid-location grid k) np)) nil ;; Not valid if the node is placed and not at this grid square
                        :else {np k}
                      )
                    )
                )]
                (if (some #(nil? %) newps)
                  nil
                  (into {} newps)
                )
              )
            ))
          ))))]
            ;; #spy/d newstates
            (let [processednewstates (remove nil? (for [state newstates]
              (let [
                  freqs (frequencies (vals state))
                  newlast (into #{} (remove #(grid-contains? grid %) (vals state)))
                  newremaining (apply disj remaining (vals state))
                  newgrid (into grid state)
                ]
                  (cond 
                    (some #(< 1 %) (vals freqs)) nil
                    (unique-grid checked (finger-print-grid newgrid))
                      [{
                        :last newlast
                        :remaining newremaining
                        :grid newgrid
                      } (* (count newremaining) (squarea newgrid))]
                    :else (println "skipping none unique grid")
                  )
              )
            ))]
              ;; #spy/d processednewstates
              (recur (into (pop queue) processednewstates) (conj-checked checked (finger-print-grid grid)) (inc iterations) (min (count remaining) bestsol))
            )
          )
        )
      )
    )
  )
)

(defn bfs-populate-from-corner
  [adjmap]

  (defn check-point
    [grid l [p k]]
    
    ;; #spy/p [l p k] 
    (let [np (list (+ (first (get-grid-location grid l)) (first p)) (+ (second (get-grid-location grid l)) (second p)))]
      ;; #spy/p [l np k]
      (cond 
        (and (contains? grid np) (not= (get grid np) k)) nil ;; Not valid if the grid square is occupied and not by this node
        (and (grid-contains? grid k) (not= (get-grid-location grid k) np)) nil ;; Not valid if the node is placed and not at this grid square
        :else {np k}
      )
    )
  )

  (defn expand-point
    [adjmap grid from]

    ;; #spy/d [from grid]
    (let [orgcon (get adjmap from)]
      (cond 
        (some true? (for [n orgcon]
          (and (grid-contains? grid n) (not= (manhat-dist (get-grid-location grid n) (get-grid-location grid from)) 1))
        )) nil
        :else
        (let [connected (apply disj orgcon from (vals grid))]
          (for [n (zip-combinations connected #{'(1 0) '(0 1)})]
            (into {} (remove nil? (map #(check-point grid from %) n))) ;; collection of points (map of list and value)
          )
        )
      )
    )
  )

  (defn expand-across-states
    [states]
    ;; #spy/d states
    (remove nil? (for [state (apply combo/cartesian-product states)]
      (let [merged (apply merge-with (fn [a b] (if (= a b) a nil)) state)]
        (if (some #(< 1 %) (vals (frequencies (vals merged)))) nil
        merged)
      )
    ))
  )

  #spy/p adjmap
  #spy/p (sort (keys adjmap))
  #spy/p (count adjmap)
  (let [start (find-corner adjmap)]
    #spy/d start

    (loop [queue  (priority-map  
                    { :last       (list start)
                      :remaining  (disj (into #{} (keys adjmap)) start)
                      :grid       {'(0 0) start}
                    } 0)
            iterations  0
            bestsol     (count adjmap)
          ]
      (if (empty? queue) 
        (throw (Exception. "No Solutions"))
        (let [[currentstate _] (peek queue)
          last (get currentstate :last)
          remaining (get currentstate :remaining)
          grid (get currentstate :grid)]

          ;; (println currentstate)
          ;; (println checked)
          (if (= (mod iterations sentinal-print) 0) (printf "%6d iteration, best solution %d, %d points on boundary\n" iterations bestsol (count last)))
          (if (= (mod iterations (* sentinal-print 10)) 0) (common/grid-draw grid))
          ;; (if (and (> iterations 0) (= (mod iterations 2) 0)) (throw (Exception. "ebreak")))
          (flush)

          (cond 
            (and (empty? remaining) (min-square? grid)) grid
            (and (empty? remaining) (not (min-square? grid))) (recur (pop queue) (inc iterations) (min (count remaining) bestsol))
            :else
              (let [processedstates (for [state (expand-across-states (map #(expand-point adjmap grid %) last))]
                (let [
                    newlast (remove #(grid-contains? grid %) (vals state))
                    newremaining (apply disj remaining (vals state))
                    newgrid (into grid state)
                  ]
                  [{
                    :last newlast
                    :remaining newremaining
                    :grid newgrid
                  } (* (count newremaining) (squarea newgrid))]
                )
              )]
                (recur (into (pop queue) processedstates) (inc iterations) (min (count remaining) bestsol))
              )
          )
        )
      )
    )
  )
)

(defn bfs-populate-from-corner-fast
  [adjmap]
  
  ;; #spy/p adjmap
  ;; #spy/p (sort (keys adjmap))
  ;; #spy/p (count adjmap)

  (defn identify-fixed-nodes
  [adjmap grid last]
    ;; #spy/d [last]
    (keep (fn [[k v]] (when (> v 1) k)) (frequencies (apply concat (map #(apply disj (get adjmap %) (vals grid)) last))))
  )

  ;; We place a fixed node below the right most neighbour... as the node is connected tot the two neighbours the other must be to it's left... we don't check this assumption YOLO
  (defn place-fixed-node
  [adjmap grid last n]
    ;; #spy/d [last n]
    (let [topneigh (first (sort-by (fn [k] (first (get-grid-location grid k))) > (keep (fn [k] (when (some #(= k %) last) k)) (get adjmap n))))
          tnp (get-grid-location grid topneigh)
        ]
      {(list (first tnp) (+ (second tnp) 1)) n}
    )
  )

  (defn identify-unfixed-nodes
  [adjmap grid last]
    ;; #spy/d [last]
    (keep (fn [[k v]] (when (= v 1) k)) (frequencies (apply concat (map #(apply disj (get adjmap %) (vals grid)) last))))
  )

  ;; Unfixed nodes can only happen on the edges, so we just have to solve if it's the top edge or bottem edge. Proven by vibs
  (defn place-unfixed-node
    [adjmap grid last n]
    ;; #spy/d [n]
      (let [neigh (first (keep (fn [k] (when (some #(= k %) last) k)) (get adjmap n)))
            neighp (get-grid-location grid neigh)]
        (if (= (first neighp) 0) {(list 0 (+ (second neighp) 1)) n}
        {(list (+ (first neighp) 1) 0) n})
      )
  )

  (let [start (find-corner adjmap)]
    (loop [queue  (priority-map  
                        { :last       (list start)
                          :remaining  (disj (into #{} (keys adjmap)) start)
                          :grid       {'(0 0) start}
                        } 0)
                iterations  0
                bestsol     (count adjmap)
              ]
      (if (empty? queue) 
        (throw (Exception. "No Solutions"))
        (let [[currentstate _] (peek queue)
          last (get currentstate :last)
          remaining (get currentstate :remaining)
          grid (get currentstate :grid)]

          ;; (println currentstate)
          ;; (println checked)
          (if (= (mod iterations sentinal-print) 0) (printf "%6d iteration, best solution %d, %d points on boundary\n" iterations bestsol (count last)))
          (if (= (mod iterations (* sentinal-print 10)) 0) (common/grid-draw grid))
          ;; (if (and (> iterations 0) (= (mod iterations 2) 0)) (throw (Exception. "ebreak")))
          (flush)

          (cond 
            (and (empty? remaining) (min-square? grid)) grid
            (and (empty? remaining) (not (min-square? grid))) (recur (pop queue) (inc iterations) (min (count remaining) bestsol))
            :else
              (let [newplacement
                (let [fixedplace (into {} (for [fixed (identify-fixed-nodes adjmap grid last)] (place-fixed-node adjmap grid last fixed)))]
                  (if (= (count fixedplace) 0) ;;this can only happen on the very first iteration as all subsequent iterations have at least some fixing anchors
                    (zipmap ['(1 0) '(0 1)] (apply concat (map #(apply disj (get adjmap %) (vals grid)) last)))
                    (into fixedplace (for [unfixed (identify-unfixed-nodes adjmap grid last)] (place-unfixed-node adjmap grid last unfixed)))
                    )
                )
              ]
                ;; #spy/p newplacement
                (let [
                      newlast (remove #(grid-contains? grid %) (vals newplacement))
                      newremaining (apply disj remaining (vals newplacement))
                      newgrid (into grid newplacement)
                      newstate {
                        :last newlast
                        :remaining newremaining
                        :grid newgrid
                      }
                    ]
                  ;; #spy/p newstate
                  (recur (assoc (pop queue) newstate (* (count newremaining) (squarea newgrid))) (inc iterations) (min (count remaining) bestsol))
                )
              )
          )
        )
      )
    )
  )
)

(defn solve-internal
  [adjmap]
  ;; #spy/p adjmap
  (let [start (first (keys adjmap))]
   (prof/profile (bfs-populate-orig adjmap start))
  )
)

(defn solve
  [s]
  (let [grid (->> s
    common/parse-input
    common/fully-hydrate
    bfs-populate-from-corner-fast
    common/grid-draw
    )
    cp (square-center grid)]
    (get grid cp)
  )
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      solve))
)