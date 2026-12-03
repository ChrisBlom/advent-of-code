(ns adventofcode.2026.day03
  (:require
   [adventofcode.utils :as u]
   [clojure.string :as str]))

(defn parse [s]
  (mapv vec (str/split-lines s)))

(defn trees [s]
  (->> s
       parse
       u/grid-seq
       (filter (comp #{\#} second))
       (map first)
       (into (sorted-set))))

(defn square? [ts [ly lx] [ry rx]]
  (assert (= ly ry))
  (assert (> rx lx))
  (let [ size (- rx lx)
        bl [(+ ly size) lx]
        br [(+ ry size) rx]]
    (and
     (ts bl)
     (ts br))))

(defn square-rot? [ts ul ur]
  (let [ [dy dx :as delta] (u/v- ur ul)
        br (u/v+ ur (u/rot-right delta))
        bl (u/v+ ul (u/rot-right delta))]
    (and
     ;;  only check in clockwise directions
     (> dx 0)

     (ts br)
     (ts bl))))

(defn count-squares [ts]
  (if (seq ts)
    (let [ [y x :as h] (first ts)
          same-line (take-while #(= y (first %)) (rest ts))]
      (+
       (apply + (for [ l same-line :when (square? ts h l )] 1))
       (count-squares (disj ts h))))
    0))

(defn count-squares-rot [ts]
  (if (seq ts)
    (let [ h (first ts)]
      (+
       (count (filter (fn [c] (square-rot? ts h c)) ts))
       (count-squares-rot (disj ts h))))
    0))

(assert (= 30
           (count-squares (trees "#####
#####
#####
#####
#####"))))

(assert (= 6
           (count-squares-rot (trees "..#....
....#..
.#....#
...#...
#....#.
..#....
....#.."))))

(assert (= 196
           (count-squares-rot (trees "#######
#######
#######
#######
#######
#######
#######"))))


{:part-1
 (count-squares (trees (user/day-input)))
 :part-2
 (count-squares-rot (trees (user/day-input)))}
