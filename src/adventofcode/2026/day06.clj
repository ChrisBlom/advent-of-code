(ns adventofcode.2026.day06
  (:require
   [adventofcode.utils :as u]
   [clojure.math]
   [clojure.set :as set]
   [clojure.string :as str]))

(def ex "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")

(defn parse-line [line]
  (let [ [l rss] (str/split line #"-")
        rs (str/split rss #",")]

    (for [r rs]
      (vec (sort (map parse-long [l r]))))))

(defn parse [lines]
  (mapcat parse-line (str/split-lines lines)))

(defn node-edges [edges]
  (reduce (fn [acc [l r]]
            (-> acc
                (update l (fnil conj (sorted-set)) r )
                (update r (fnil conj (sorted-set)) l)))
          (sorted-map)
          edges))

(defn remove-nodes [ne to-remove]
  (apply dissoc
         (update-vals ne
                      (fn [s]
                        (set/difference s (set to-remove))))
         to-remove))

(defn edge-nodes [ne]
  (keep (fn [[n es]]
          (when
              (<= (count es) 2)
            n))
       ne))

(defn step [ne]
  (remove-nodes ne (edge-nodes ne)))

(defn part-1 [input]
  (->> input
       parse
       node-edges
       (iterate step)
       (take-while seq)
       last
       (ffirst)))

(def ref-coords
  {1 [47 30]
   2 [29 59]
   3 [56 35]})

(def ref-coords-ex
  {1 [11 20]
   2 [10 22]
   3 [12 20]})

(defn coordinates
  "assign coordinates by staring from an arbitraty
   corner, and walking around the perimeter in a spiral inwards"
  [g-]
  (loop [g      g-
         prev   nil
         cur    (first (edge-nodes g-))
         pos    [0 0]
         dir    [0 1]
         coords {}]
    (let [coords (assoc coords cur pos)
          ng (remove-nodes g [cur])
          candidates (g cur)
          ;; follow edge, straight ahead: no common neighbour with prev except cur
          straight (when prev
                     (first (remove #(seq (disj (set/intersection (g- %) (g- prev)) cur))
                                    candidates)))]
      (cond
        (empty? candidates) coords                                          ; centre, done
        straight (recur ng cur straight (u/v+ pos dir) dir coords)
        ; corner or ring end: turn
        :else (let [d (if prev (u/rot-right dir) dir)]
                (recur ng
                       cur
                       (first candidates)
                       (u/v+ pos d)
                       d
                       coords))))))


(defn affine-transformation [ref-coords coords]
  (let [[[n1 [rx1 ry1]]
         [n2 [rx2 ry2]]
         [n3 [rx3 ry3]]]
        (seq ref-coords)

        [cx1 cy1] (coords n1)
        [cx2 cy2] (coords n2)
        [cx3 cy3] (coords n3)

        Q [ [rx1 rx2 rx3]
            [ry1 ry2 ry3]
            [  1   1   1]]

        P [[cx1 cx2 cx3]
           [cy1 cy2 cy3]
           [  1   1   1]]

        M (u/m* Q (u/invert P))
        ]
    (fn [ [x y]]
      (pop (u/mv* M [x y 1])))))



(defn part-2 [in ref-coords n]
  (let [coords  (coordinates (node-edges (parse in)))
        t (affine-transformation ref-coords coords)]
    (t (coords n))
    ))

(= (part-2 ex ref-coords-ex 7)
   [12 22])


{:part-1 (part-1 (user/day-input))
 :part-2 (part-2 (user/day-input) ref-coords 2026)}


(comment

  (user/graphviz

    (println "graph {")
    (doseq [ [n [x y]  ] (coordinates (node-edges (parse ex)))]
      (printf "%s [label=\"%s (%s,%s)\"]\n" n n  x y))

    (doseq [ [s ts] (node-edges (parse ex))
            t ts         :when (< s t)]
      (printf "%s -- %s \n" s t))

    (println "}"
             )
    )

  (user/graphviz

    (println "graph {")
    (doseq [ [n [x y]  ] (coordinates (node-edges (parse (user/day-input))))]
      (printf "%s [label=\"%s (%s,%s)\"]\n" n n  x y))

    (doseq [ [s ts] (node-edges (parse (user/day-input)))
            t ts         :when (< s t)]
      (printf "%s -- %s \n" s t))

    (println "}"
             )
    ))
