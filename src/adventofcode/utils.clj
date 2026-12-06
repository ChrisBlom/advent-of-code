(ns adventofcode.utils
  (:require [clojure.data.priority-map :as pm]))

(defn update!
  [m k f]
  (assoc! m k (f (get m k))))

(def up [-1 0])
(def down [1 0])
(def right [0 1])
(def left [0 -1])

(def dirs [up down left right])

(defn v+

  ([a b]
   [(+ (a 0) (b 0))
    (+ (a 1) (b 1))])
  ([a b c]
   [(+ (a 0) (b 0) (c 0))
    (+ (a 1) (b 1) (c 1))]))

(defn v- [a b]
  [(- (a 0) (b 0))
   (- (a 1) (b 1))])

(defn grid-neighbours [yx]
  (map #(v+ yx %) dirs))

(defn grid-neighbours-8 [ [y x]]
  (for [ dy (range -1 2)
         dx (range -1 2)
        :when (not (and (zero? dy) (zero? dx)))]
    [(+ y dy) (+ x dx)]))

(defn grid-positions [grid]
  (for [y (range 0 (count grid))
        x (range 0 (count (grid 0)))]
    [y x]))

(defn grid-seq [grid]
  (reduce concat (map-indexed (fn [y line]
                                (map-indexed (fn [x v] [[y x] v]) line))
                              grid)))

(defn grid-map
  "takes a fn with two args [y x] and v
   Applies the function for each [y x] position and value at that position
   of the grid and returns a seq of the results"
  [pos-value-fn grid]
  (map-indexed (fn [y line]
                 (map-indexed (fn [x v] (pos-value-fn [y x] v)) line))
               grid))

(def up [-1 0])
(def down [1 0])
(def right [0 1])
(def left [0 -1])

(defn rot-left
  "rotate 90 degree counter-clockwise"
  [[x y]]
  [ (- y) x])

(defn rot-right
  "rotate 90 degree clockwise"
  [[x y]]
  [ y (- x)])


(assert (= right (rot-right up)))
(assert (= left (rot-left up)))


(defn distinct-by [f coll]
  (let [step (fn step [xs seen]
               (lazy-seq
                ((fn [[x :as xs] seen]
                   (when-let [s (seq xs)]
                     (let [k (f x)]
                       (if (contains? seen k)
                         (recur (rest s) seen)
                         (cons x (step (rest s) (conj seen k)))))))
                 xs seen)))]
    (step coll #{})))

(defn counting [pred coll]
  (let [s (volatile! 0)]
    (doseq [x coll]
      (when (pred x)
        (vswap! s inc)))
    @s))

(comment
  (distinct-by :a [{:a 1 :b 1}
                   {:a 2 :b 1}
                   {:a 3 :b 1}
                   {:a 3 :b 1} ]))

(defn dijkstra [start-state next-states-fn dist-fn target-state? state-key]
  (let [nid (volatile! 0)
        fresh-id (fn [] (vswap! nid inc))]
    (loop [todo (pm/priority-map-keyfn dist-fn (fresh-id) start-state)
           seen-states (transient {})
           c 0]
      (if-some [ [_ state] (peek todo)] ; entry with lowest dist-fn
        (cond
          (> c 10000000)
          (throw (ex-info "max iterations reached" {:visited-states (count seen-states)} ))

          (target-state? state)
          state

          (let [found (contains? seen-states (state-key state))]
            (or
             ;; already explored this state
             (:visited found)
             ;; there is already a shorter path to this position
             (> (dist-fn state)
                (dist-fn found))))

          (recur (pop todo)
                 seen-states
                 (inc c))
          :else
          (let [succ (next-states-fn state)]
            (recur (-> todo
                       pop
                       (into (map vector (repeatedly fresh-id) succ)))
                   (update! seen-states state-key
                            (fn [lowest]
                              (assoc (if (< (dist-fn state)
                                            (dist-fn lowest Long/MAX_VALUE))
                                       state
                                       lowest)
                                     :visited true)))
                   (inc c))))
        {:err seen-states}))))



(inc 0 )
(inc 1 )

(defn take-while+
  "like `take-while` but includes the first
   item where (pred item) does not return logical true"
  [pred coll]
  (lazy-seq
   (when-let [s (seq coll)]
     (if (pred (first s))
       (cons (first s) (take-while+ pred (rest s)))
       (list (first s))))))

(import '[java.util.concurrent.atomic AtomicLong])

(defmacro fn-memoized [name args & body]
  `(let [cache# (volatile! {})
         hits# (AtomicLong.)
         misses# (AtomicLong.)]
     (with-meta
       (fn ~name [~@args]
         (if-let [hit# (get @cache# ~args)]
           (do (.incrementAndGet hits#)
               hit#)
           (let [res# (do ~@body)]
             (.incrementAndGet misses#)
             (vswap! cache# assoc ~args res#)
             res#)))
       {#_#_:cache @cache#
        :hit hits#
        :misses misses#})))

(let [f (fn-memoized a [x] (inc x))]
  (f 1)
  (meta f))



(defn dot [a b]
  (reduce + (map * a b)))


(defn transpose [a]
  (apply mapv (partial vector) a ))

(defn m* [a b]
  (vec (for [row a]
        (vec(for [col (transpose b)]
              (dot row col))))))


(defn mv*
  "multiply a matrix with a row vector"
  [m v]
  (reduce into [] (m* m (transpose [v]))))

(defn invert
  "Inverts a square matrix given as a vector of row vectors.
   Throws if the matrix is singular."
  [m]
  (let [n   (count m)
        ;; augment each row with the matching identity row: [A | I]
        aug (mapv (fn [row i]
                    (into (vec row) (map #(if (= % i) 1 0) (range n))))
                  m (range n))]
    (loop [a aug
           col 0]
      (if (= col n)
        (mapv #(subvec % n) a)          ; right half is A^-1
        (let [ ;; partial pivoting: row with largest |value| in this column
              pivot (apply max-key #(Math/abs (double (get-in a [% col])))
                           (range col n))
              pv    (get-in a [pivot col])]
          (when (zero? pv)
            (throw (ex-info "Matrix is singular" {:matrix m})))
          (let [a    (assoc a col (a pivot) pivot (a col)) ; swap rows
                prow (mapv #(/ % pv) (a col)) ; normalise pivot row
                a    (mapv (fn [i row]
                             (if (= i col)
                               prow
                               (let [f (row col)]
                                 (mapv - row (map #(* f %) prow)))))
                           (range n) a)]
            (recur a (inc col))))))))



(assert (= (m* [[1 0] [0 1]] [[1 0] [0 1]] ) [[1 0] [0 1]]))
(assert (= (m* [[1 0] [0 1]] [[4 0] [0 4]] ) [[4 0] [0 4]]))
