(ns partB
  (:require [clojure.string :as str]
             [common :as common]
             [partA :as partA]
             [clojure.data.priority-map :refer [priority-map]]
             [clojure.set :as set]))

(defn solve-grid-cycle-bfs
  [initgrid]

  (def exits-map {
    :J #{:up :left}
    :L #{:up :right}
    :7 #{:down :left}
    :F #{:down :right}
    :- #{:left :right}
    :I #{:up :down}
  })

  (def node-from-exits-map {
    #{:up :left} :J
    #{:up :right} :L
    #{:down :left} :7
    #{:down :right} :F
    #{:left :right} :-
    #{:up :down} :I
  })

  (def exit-delta-map {
    :left '(-1,0)
    :right '(1,0)
    :up '(0,-1)
    :down '(0,1)
  })

  (def delta-map {
    '(-1,0) :left 
    '(1,0) :right 
    '(0,-1) :up 
    '(0,1) :down
    })

  (defn +delta
    [node delta]
    (list (+ (first node) (first delta)) (+ (second node) (second delta)))
  )

  (let [known (atom {})]
    ;; We'll start a backtracking search, we first figure out all the potential types that could go here, we then generate all those possible states
    (loop [queue (priority-map  
                  { :cur        (first (for [[p v] initgrid :when (= v :unset)] p))
                    :grid       initgrid
                    :visited    #{}
                  } (count initgrid))
          iterations 0
          best       (count (for [n (vals initgrid) :when (= n :unset)] true))]
    
      (if (or (empty? queue)) ;;(< 7 iterations)
        (throw (ex-info "No solution" {:iterations iterations :empty (empty? queue)}))
        (let [[currentstate nodes] (peek queue)
          cur (get currentstate :cur)
          grid (get currentstate :grid)
          visited (get currentstate :visited)]

          ;; #spy/d currentstate
          ;; #spy/d unset
          ;; #spy/d cur
          ;; (common/draw-grid grid)

          (if (= (mod iterations 500) 0)
            (let [unsetspace (count (for [n (vals initgrid) :when (= n :unset)] true))
                  unsetcur (count (for [n (vals grid) :when (= n :unset)] true))
                  ]
              (printf "Iteration %d, best solution: %d (%d%%), current rebuild %d (%d%%), state space %d\n" 
                iterations 
                best 
                (int (/ (* 100 (- unsetspace best)) unsetspace))
                unsetcur
                (int (/ (* 100 (- unsetspace unsetcur)) unsetspace)) 
                (count queue))
              )
          )
          (flush)

          (defn cond-check
            [np dir]

            (cond
              (and (= dir :left) (= (grid np) :L)) true
              (and (= dir :left) (= (grid np) :F)) true
              (and (= dir :left) (= (grid np) :-)) true
              (and (= dir :right) (= (grid np) :J)) true
              (and (= dir :right) (= (grid np) :7)) true
              (and (= dir :right) (= (grid np) :-)) true
              (and (= dir :up) (= (grid np) :7)) true
              (and (= dir :up) (= (grid np) :F)) true
              (and (= dir :up) (= (grid np) :I)) true
              (and (= dir :down) (= (grid np) :L)) true
              (and (= dir :down) (= (grid np) :J)) true
              (and (= dir :down) (= (grid np) :I)) true
              :else false
            )
          )

          (cond 
          (not (= (initgrid cur) :unset)) ;; This node is known in the original grid, we want to short circuit out of the wall
            (if (contains? @known cur)
              (let [[exit wallvisted] (get @known cur)]
                (if (contains? visited cur)
                  (recur (pop queue) (inc iterations) best) ;; We ended up at a visited node, so this whole solution is bad.
                  (recur (into (pop queue) (list [{:cur exit :grid grid :visited (set/union visited wallvisted)} (dec nodes)])) (inc iterations) best)
                )
              )
              (let [[exit last wallvisted] (loop [inwall cur
                    vistedwall (into #{} (list (some #(when (contains? visited %) %) (for [e (exits-map (grid cur))] (+delta cur (exit-delta-map e))))))]
                  (if-let [neigh (some #(when (not (contains? vistedwall %)) %) (for [e (exits-map (initgrid inwall))] (+delta inwall (exit-delta-map e))))] ;; Search through the known until we loop or we exit the wall
                    (if (= (initgrid neigh) :unset)
                      [neigh inwall (set/difference (conj vistedwall inwall) visited)]
                      (recur neigh (conj vistedwall inwall))
                    )
                  )
                )]
                (if (< 1 (count wallvisted)) ;; single steps are ambiguous so we don't cache them
                  (do
                    (swap! known assoc cur (list exit wallvisted))
                    (if-let [neigh (some #(when (not (contains? wallvisted %)) %) (for [e (exits-map (initgrid cur))] (+delta cur (exit-delta-map e))))]
                      (swap! known assoc last (list neigh wallvisted))
                    )
                  )
                )
                (if (contains? visited exit) ;; We ended up at a visited node, so this whole solution is bad. We do still learn where it went though.
                  (recur (pop queue) (inc iterations) best)
                  (recur (into (pop queue) (list [{:cur exit :grid grid :visited (set/union visited wallvisted)} (dec nodes)])) (inc iterations) best)
                )
              )
            )
          :else ;; Not solved
            ;; we get the potential connectivity
            (let [[x y] cur
                  congrid (apply merge (for [[[dx dy] dir] delta-map
                    :let [
                      np (list (+ x dx) (+ y dy))
                    ]
                ]
                (cond
                  (not (contains? grid np)) {dir :nc}
                  (= (grid np) :obs) {dir :nc}
                  (= (grid np) :unset) {dir :con}
                  (cond-check np dir) {dir :firm}
                  :else {dir :nc}
                )
              ))]
              (if (= 2 (get (frequencies (vals congrid)) :firm 0)) ;; if both sides are solved then we have a forced solution, so figure it out and use it
                (if-let [forced (node-from-exits-map (into #{} (for [[d dtype] congrid :when (= :firm dtype)] d)))]
                  (if (= 1 (count (for [n (vals grid) :when (= n :unset)] true))) ;; Found a potential solution
                    ;; If there exists a valid connection on a visited node, it's a good solution, otherwise discard
                    (into grid {cur forced})                    
                    (if-let [neigh (some #(when (not (contains? visited %)) %) (for [e (exits-map forced)] (+delta cur (exit-delta-map e))))] 
                      (recur (into (pop queue) (list [{:cur neigh :grid (into grid {cur forced}) :visited (conj visited cur)} (dec nodes)])) (inc iterations) (min best (count (for [n (vals grid) :when (= n :unset)] true))))
                      (recur (pop queue) (inc iterations) best) ;; if their is not viable solution we discard this state as it is not viable
                    )
                  )
                  (recur (pop queue) (inc iterations) best) ;; if their is not viable solution we discard this state as it is not viable
                )
                (let [nextstates (for [[d1 d1type] congrid :when (= :firm d1type)
                                       [d2 d2type] congrid :when (= :con d2type)
                                       :let [cand (node-from-exits-map #{d1 d2})]
                                      ]
                    (let [neigh (some #(when (not (contains? visited %)) %) (for [e (exits-map cand)] (+delta cur (exit-delta-map e))))]
                      [{:cur neigh :grid (into grid {cur cand}) :visited (conj visited cur)} (dec nodes)]
                    )
                  )]
                    ;; #spy/d nextstates
                    (recur (into (pop queue) nextstates) (inc iterations) (min best (count (for [n (vals grid) :when (= n :unset)] true))))
                )
              )
            )
          )
        )
      )
    )
  )
)

(defn solve-grid-cycle
  [initgrid]

  (def exits-map {
    :J #{:up :left}
    :L #{:up :right}
    :7 #{:down :left}
    :F #{:down :right}
    :- #{:left :right}
    :I #{:up :down}
  })

  (def node-from-exits-map (into {} (for [[k v] exits-map] {v k})))

   (def delta-map {
    '(-1,0) :left 
    '(1,0) :right 
    '(0,-1) :up 
    '(0,1) :down
    })

  (def exit-delta-map (into {} (for [[k v] delta-map] {v k})))

  (def dir-swap {
    :up :down
    :left :right
    :down :up
    :right :left
  })

  (defn +delta
    [node delta]
    (list (+ (first node) (first delta)) (+ (second node) (second delta)))
  )

  (defn get-delta
    [node1 node2]
    (list (- (first node2) (first node1)) (- (second node2) (second node1)))
  )

  (defn get-delta-mag
    [node1 node2]
    (let [[dx dy] (get-delta node1 node2)]
      (+ (abs dx) (abs dy))
    )
  )

  (defn +dir
    [node dir]
    (+delta node (exit-delta-map dir))
  )

  (defn get-dir
    [node1 node2]

    ;; #spy/d [node1 node2]
    (delta-map (get-delta node1 node2))
  )

  (defn segment-join
    [seg1 seg2]

    ;; #spy/d [seg1 seg2]
    (let [s1ends (seg1 :endpoints)
          s2ends (seg2 :endpoints)]
        (first (remove nil? (for [s1end     s1ends
                                  s2end     s2ends
                                  :let [[p1 dir1] s1end
                                        [p2 dir2] s2end
                                        delta     (get-delta p1 p2)
                                        delta-mag (get-delta-mag p1 p2)
                                        ]
                                  :when (= 1 delta-mag)]
          (if (= dir1 (delta-map delta) (dir-swap dir2))
            {:nodes (set/union (seg1 :nodes) (seg2 :nodes)) :endpoints (set/union (disj s1ends s1end) (disj s2ends s2end))}
          )
        )))
    )
  )

  (defn segment-reducer
    [acc item]

    ;; #spy/d [acc item]

    (loop [new item
            segments acc]
      (if-some [[idx merged]  (some (fn [[i seg]]
                                      (when-some [result (segment-join seg new)] [i result])
                                    )
                                (map-indexed vector segments))]
        (recur merged (into (subvec segments 0 idx) (subvec segments (inc idx))))
        (conj segments new)                        
      )
    )  
  )

  (defn init-segments
    []

    (loop [available (into #{} (for [[p v] initgrid :when (and (not= v :unset) (not= v :obs))] p))
            segments []]

      (if (= 0 (count available))
        segments
        (let [favail  (first available)
              ep1-dir (first (exits-map (initgrid favail)))
              ep2-dir (second (exits-map (initgrid favail)))]

          (let [[endpoints nodes] 
            (loop [endpoints  #{(list favail ep1-dir) (list favail ep2-dir)}
                  nodes    #{favail}
                  queue    (list (list (+dir favail ep1-dir) (list favail ep1-dir)) (list (+dir favail ep2-dir) (list favail ep2-dir)))]
              (if (= 0 (count queue))
                [endpoints nodes]
                (let [[cand [src src-dir]] (first queue)]
                  (if (contains? available cand)
                    (let [cand-dir (first (disj (exits-map (initgrid cand)) (dir-swap src-dir)))]
                      (recur (conj (disj endpoints (list src src-dir)) (list cand cand-dir)) (conj nodes cand) (conj (rest queue) (list (+dir cand cand-dir) (list cand cand-dir))))
                    )
                    (recur endpoints nodes (rest queue))
                  )
                )
              )
            )]
            (recur (set/difference available nodes) (conj segments {:nodes nodes :endpoints endpoints}))
          )
        )
      )
    )
  )

  ;; This is a variation on p1, first we are going to grab all set node and add them to a set of segments
  ;;  A segment is a set of point and a set of endpoints, and endpoint is a map of a point and a connectivity set (connectivity out of the segment)
  ;; We then process all unset nodes in the grid and build a connectivity grid for them, that is a grid (map keyed on a point) where the value is a connectivity set
  ;; loop while any unset nodes exist
  ;;  Reduce the segments by extracting all endpoints:
  ;;    if there is a connectivity pair between two endpoint of the correct adjacency then union the point sets remove the connected endpoints and merge the endpoint sets
  ;;  for all segments, check that the step off points (that is a neighbour out of the segment from an endpoint) has any neighbour by the connectivity grid is a neighbour of the other endpoint
  ;;      ((This seems like a set intersection of all step off point neighbours))
  ;;    if such a forced closer exists (that is, a node that if populated in a certain way would force closing the cycle), we can remove the associated connectivity: from both step-offs to the neighbour, and from the neighbour to set-offs
  ;;  Check the connectivity grid for any nodes now fully constrained, add to new segment, remove from the unset nodes set

  (loop [segments (init-segments) ;; grab all set node and add them to a set of segments
        congrid   (into {} (for [[p v] initgrid :when (= v :unset)] ;; process all unset nodes in the grid and build a connectivity grid for them, that is a grid (map keyed on a point) where the value is a connectivity set
                            {p (apply merge-with set/union (remove nil? (for [[delta dir] delta-map
                                :let [
                                  np (+delta p delta)
                                  npt (initgrid np)
                                ]]
                                (cond 
                                  (not (contains? initgrid np)) nil
                                  (= npt :obs) nil
                                  (= npt :unset) {:con #{dir} :firm #{}}
                                  (contains? (exits-map npt) (dir-swap dir)) {:con #{dir} :firm #{dir}}
                                  :else nil
                                )
                              )))
                            }))
        grid      initgrid
        iter      0
        ]

    #spy/p "TOL"
    ;; (common/draw-grid grid)
    ;; #spy/d segments
    ;; #spy/d congrid

    (if (= 0 (mod iter 1))
      (printf "Iteration %d\n" iter)
    )

    (let [[p1segments p1congrid p1grid] 
        (loop [
          segments  segments
          congrid   congrid
          grid      grid
          iter      0
          ]
          ;; #spy/p "Inner solve"
          ;; (common/draw-grid grid)
          ;; #spy/d segments
          ;; #spy/d congrid

          (if (= 0 (mod iter 1))
            (printf "\tIteration %d\n" iter)
          )

          (let  [[dsgements dcongrid rcongrid dgrid]
              (reduce (fn [[dsgementsacc dcongridacc rcongridacc dgridacc] [dsgementsn dcongridn rcongridn dgridn]]
                  ;; #spy/d [dsgementsacc dcongridacc rcongridacc dgridacc]
                  ;; #spy/d [dsgementsn dcongridn rcongridn dgridn]
                  [(conj dsgementsacc dsgementsn) (concat dcongridacc dcongridn) (conj rcongridacc rcongridn) (conj dgridacc dgridn)]) [[][][][]]
                (for [[p cons] congrid
                  :when (or (= 2 (count (cons :con))) (= 2 (count (cons :firm))))
                  :let [ncon (cond
                                (= 2 (count (cons :con))) (cons :con)
                                (= 2 (count (cons :firm))) (cons :firm))]]

                [
                  {:nodes #{p} :endpoints (into #{} (for [e ncon] (list p e)))}
                  (into [] (for [[delta dir] delta-map
                                :let [np (+delta p delta) 
                                      neighcon (congrid np)]
                                :when (contains? congrid np)]
                            (cond 
                              (contains? ncon dir) {np {:con (neighcon :con) :firm (conj (neighcon :firm) (dir-swap dir))}}
                              :else {np {:con (disj (neighcon :con) (dir-swap dir)) :firm (neighcon :firm)}}
                            )
                            
                  ))
                  p
                  {p (node-from-exits-map ncon)}
                ]
              ))
            ]
            ;; #spy/p "computed deltas"
            ;; #spy/d [dsgements dcongrid rcongrid dgrid]
            (def congrid-merge (fn [cg1 cg2] cg1 {:con (set/intersection (cg1 :con) (cg2 :con)) :firm (set/union (cg1 :firm) (cg2 :firm))}))
            (if (some seq [dsgements dcongrid rcongrid dgrid])
              (recur 
                (reduce segment-reducer [] (into segments dsgements))
                (reduce dissoc (apply merge-with congrid-merge congrid dcongrid) rcongrid)
                (into grid dgrid)
                (inc iter)
              )
              [segments congrid grid]
            )
          )
        )
      ]

      ;; #spy/d [p1segments p1congrid]
      ;; (common/draw-grid p1grid)

      (if (= 1 (count p1segments))
        p1grid
        (let [dcongrid
            (for [s p1segments
                  :let [endpoints (s :endpoints)
                        [ep1 dir1] (first endpoints) 
                        [ep2 dir2] (first (rest endpoints))
                        sop1 (+dir ep1 dir1)
                        sop2 (+dir ep2 dir2)
                        sop1-neigh  (disj (into #{} (for [d ((p1congrid sop1) :con)] (+dir sop1 d))) ep1)
                        ]
                  :when (contains? sop1-neigh sop2)]
              {
                sop1 {:con (disj ((p1congrid sop1) :con) (get-dir sop1 sop2)) :firm ((p1congrid sop1) :firm)}
                sop2 {:con (disj ((p1congrid sop2) :con) (get-dir sop2 sop1)) :firm ((p1congrid sop2) :firm)}
              }
            )
          ]
          (if (and (= p1segments segments) (= 0 (count dcongrid)))
            (do
              #spy/d [p1segments p1congrid]
              (common/draw-grid p1grid)
              (throw (ex-info "Stuck"))
            )
            (recur 
              p1segments
              (into p1congrid dcongrid)
              p1grid
              (inc iter)
            )
          )
        )
      )
    )
  )
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      common/parse-input
      common/draw-grid
      partA/solve-grid
      common/draw-grid
      solve-grid-cycle
      common/draw-grid
      partA/compute-grid-cost
      ))
)