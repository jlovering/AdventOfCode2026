(ns partB
  (:require [clojure.string :as str]
             [common :as common]
             [partA :as partA]
             [clojure.core.logic :as logic]
             [clojure.core.logic.fd :as fd]))

(defmacro when-some* [bindings & body]
  (if (empty? bindings)
    `(do ~@body)
    `(when-some [~(first bindings) ~(second bindings)]
       (when-some* ~(drop 2 bindings) ~@body))))

(defn hydrate-inverted
  [instructions]

  (defn process-relative
    [node inst]

    ;; #spy/d [node inst]
    (let [s (get (get inst :rel) :source) 
          [dx dy]  (get (get inst :rel) :offset)]
        {s (list {:type :relative :rel {:source node :offset (list (* -1 dx) (* -1 dy))}})
         node (list inst)}
    )
  )

  (defn process-interpolate
    [node inst]

    ;; #spy/d [node inst]
    (let [a (get (get inst :inter) :a) 
          b (get (get inst :inter) :b)]
      {node (list inst)
       b (list {:type :project :proj {:st a :ed node}})
       a (list {:type :project :proj {:st b :ed node}})}
    )
  )

  (apply merge-with concat (for [[node instlist] instructions]
    ;; (do #spy/d [node instlist]
    (into {} (for [inst instlist]
      ;; (do #spy/d [inst (get inst :type)]
      (case (get inst :type)
        :concrete {node (list inst)}
        :relative (process-relative node inst)
        :interpolate (process-interpolate node inst)
      )
      )
    ;;  )
    ;; )
    )
  ))
)

(defn equation-builder
  [instructions start]
  ;; #spy/d [start]

  (let [visited (atom #{})]
    (defn equation-builder-helper
      [node]

      (defn relative
        [source [dx dy]]
        #spy/d [source [dx dy]]
        (when-some [[sx sy] (equation-builder-helper source)]
          (list (+ sx dx) (+ sy dy))
        )
      )

      (defn interpolate
        [s1 s2]
        #spy/d [s1 s2]
        (when-some* [[s1x s1y] (equation-builder-helper s1)
              [s2x s2y] (equation-builder-helper s2)]
          (list (int (/ (+ s1x s2x) 2)) (int (/ (+ s1y s2y) 2)))
        )
      )

      (defn project
        [st ed]
        #spy/d [st ed]
        (when-some* [[stx sty] (equation-builder-helper st)
              [edx edy] (equation-builder-helper ed)
              dx (- edx stx)
              dy (- edy sty)]
          (list (+ edx dx) (+ edy dy))
        )
      )

      (if (contains? @visited node)
        nil
        (do
          (swap! visited conj node)
          (let [instlist (get instructions node)]
            (do  
              #spy/d [node instlist]
              (some (fn [inst]
                #spy/d [node inst]
                (case (get inst :type)
                  :concrete (get inst :coord)
                  :relative (relative (get (get inst :rel) :source) (get (get inst :rel) :offset))
                  :interpolate (interpolate (get (get inst :inter) :a) (get (get inst :inter) :b))
                  :project (project (get (get inst :proj) :st) (get (get inst :proj) :ed))
                )
              ) instlist)
            )
          )
        )
      )
    )
  )

  (equation-builder-helper start)
)

(defn squash-instructions
  [instructions]

  (into instructions (map (fn [[node instlist]]
        {node 
            (if (some (fn [inst] (= (get inst :type) :concrete)) instlist) (filter (fn [inst] (= (get inst :type) :concrete)) instlist)
            instlist
            )
        }
      ) instructions))
)

(defn solve-all-instructions
  [instructions]

  ;; #spy/d instructions

  (loop [itr-instructions instructions
        remaining         (count instructions)]
    
    ;; #spy/d itr-instructions
    (println remaining)

    (defn node-solved?
      [node]
      (let [instlist (get itr-instructions node)]
        (and (= (count instlist) 1) (= (get (first instlist) :type) :concrete))
      )
    )

    (defn inst-solvable?
      [inst]
      ;; #spy/d [inst]
      (case (get inst :type)
        :concrete true
        :relative (node-solved? (get (get inst :rel) :source))
        :interpolate (and (node-solved? (get (get inst :inter) :a)) (node-solved? (get (get inst :inter) :b)))
        :project (and (node-solved? (get (get inst :proj) :st)) (node-solved? (get (get inst :proj) :ed)))
      )
    )

    (defn node-solvable?
      [node]
      ;; #spy/d node
      (some #(inst-solvable? %) (get itr-instructions node))
    )

    (defn relative
      [inst]
      ;; #spy/d [inst]
      (let [source (get (get inst :rel) :source)
            [sx sy] (get (first (get itr-instructions source)) :coord)
            [dx dy] (get (get inst :rel) :offset)]
        ;; #spy/d [[sx sy] [dx dy]]
        {:type :concrete :coord (list (+ sx dx) (+ sy dy))}
      )
    )

    (defn interpolate
      [inst]
      (let [a (get (get inst :inter) :a)
            b (get (get inst :inter) :b)
            [s1x s1y] (get (first (get itr-instructions a)) :coord)
            [s2x s2y] (get (first (get itr-instructions b)) :coord)]
        ;; #spy/d [[s1x s1y] [s2x s2y]]
        {:type :concrete :coord (list (int (/ (+ s1x s2x) 2)) (int (/ (+ s1y s2y) 2)))}
      )
    )

    (defn project
      [inst]
      (let [st (get (get inst :proj) :st)
            ed (get (get inst :proj) :ed)
            [stx sty] (get (first (get itr-instructions st)) :coord)
            [edx edy] (get (first (get itr-instructions ed)) :coord)]
        ;; #spy/d [[stx sty] [edx edy]]
        (let [dx (- edx stx)
              dy (- edy sty)]
          {:type :concrete :coord (list (+ edx dx) (+ edy dy))}
        )
      )
    )

    (defn node-solve
      [node]
      ;; #spy/d node
      (first (for [inst (get itr-instructions node) :when (inst-solvable? inst)]
        (do
        ;; #spy/d [inst (inst-solvable? inst)]
          {node 
            (case (get inst :type)
              :concrete (list inst)
              :relative (list (relative inst))
              :interpolate (list (interpolate inst))
              :project (list (project inst))
            )
          }
        )
      ))
    )

    (let [solvable  
        (for [[node _] itr-instructions :when (and (node-solvable? node) (not (node-solved? node)))]
          (do
            (node-solve node)
          )
        )]
      (if (= (count solvable) 0) (throw (Exception. "Solution not possible")))
      (let [ne-instructions (into itr-instructions solvable)]
        (recur ne-instructions (count (for [node (keys ne-instructions) :when (not (node-solved? node))] true)))
      )
    )
  )
)

(defn linear-solver
  [instructions target]

  (let [vars #spy/p (into {} (for [node (keys instructions)] 
    (into {}
      (for [inst (instructions node)]
        (case (inst :type)
          :concrete {(str node "x") (logic/lvar) (str node "y") (logic/lvar)}
          :relative {(str node "x") (logic/lvar) (str node "y") (logic/lvar) 
                     (str ((inst :rel) :source) "x") (logic/lvar) (str ((inst :rel) :source) "y") (logic/lvar)}
          :interpolate {(str node "x") (logic/lvar) (str node "y") (logic/lvar) 
                        (str ((inst :inter) :a) "x") (logic/lvar) (str ((inst :inter) :a) "y") (logic/lvar)
                        (str ((inst :inter) :b) "x") (logic/lvar) (str ((inst :inter) :b) "y") (logic/lvar)}
        )
      )
    )
    ))
        equations #spy/p (into [] (apply concat (for [[node [inst]] instructions]
          (case (inst :type)
            :concrete
              [[ :concrete (str node "x") (first (inst :coord)) nil ]
               [ :concrete (str node "y") (second (inst :coord)) nil ]]
            :relative
              [[ :relative (str node "x") (str ((inst :rel) :source) "x") (first ((inst :rel) :offset)) ]
               [ :relative (str node "y") (str ((inst :rel) :source) "y") (second ((inst :rel) :offset)) ]]
            :interpolate
              [[ :interpolate (str node "x") (str ((inst :inter) :a) "x") (str ((inst :inter) :b) "x") ]
               [ :interpolate (str node "y") (str ((inst :inter) :a) "y") (str ((inst :inter) :b) "y") ]]
          )
        )))]

  (logic/run 1 [q]
    (logic/everyg #(fd/in % (fd/interval -100000 100000)) (vals vars))
    (logic/and* (concat
      (for [[op x-k y-k z-k] equations
            :let [x (vars x-k)
                  y (get vars y-k y-k)
                  z (get vars z-k z-k)]
            :when (= op :concrete)]
        (fd/eq (= x y))
      )
      (for [[op x-k y-k z-k] equations
          :let [x (vars x-k)
                y (get vars y-k y-k)
                z (get vars z-k z-k)]
          :when (not= op :concrete)]
        (case op
          :relative   (if (<= 0 z) 
                        (fd/eq (= x (+ y z)))
                        (let [absz (abs z)]
                          (fd/eq (= x (- y absz)))
                        )
                      )
          :interpolate (fd/eq (= (* 2 x) (+ y z)))
        )
      )))
    (logic/== q [(vars (str target "x")) (vars (str target "y"))])))
)

(defn solve
  [s]
  (as-> s v
    (common/parse-input v)
    (linear-solver v "X")
  )
)

(defn main
  []
  (println (-> "input/input.txt"
      slurp
      solve))
)