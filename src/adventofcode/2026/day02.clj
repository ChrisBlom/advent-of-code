(ns adventofcode.2026.day02
  (:require
   [clojure.string :as str]))

(def s "roygbv")

(defn steps-between [s i j]
  (if (> j i) (- j i)
      ;; wrap around
      (+ (- (count s) i) j)))

(defn distance-matrix
  [s]
  (reduce
   (fn [acc [pos target-pos target steps]]
     (assoc-in acc [pos target] {:steps steps
                                 :target target
                                 :pos target-pos} ))
   (sorted-map)
   (for [pos (range 0 (count s))
         target-pos (range 0 (count s))]
     [pos
      target-pos
      (get s (mod target-pos (count s)))
      (steps-between s pos target-pos)])))

(defn start-pos [s]
  (loop [i 0]
    (if (= \r (get s i))
      i
      (recur (inc i)))))

(defn part-1 [s program]
  (let [m (distance-matrix s)]
    (loop [pos (start-pos s)
           total-steps 0
           log []
           [step & tail] program]
      (if-not step
        total-steps
        (let [{next-pos :pos steps :steps :as s} (get-in m [pos step])]
          (assert s (str step))
          (println s)
          (recur next-pos
                 (+ total-steps steps)
                 (conj log (assoc s :step step))
                 tail))))))

(assert (= (part-1 s "obbvb")) 16)
(assert (= (part-1 s "roygbv")) 11)
(assert (= (part-1 s "vbgyor")) 30)
(assert (= (part-1 s "vvvvvv")) 35)


(defn v- [mv k n]
  (let [v (get mv k 0)
        nv (- v n)]
    (if (zero? nv)
      (dissoc mv k)
      (assoc mv k nv))))

(defn part-2 [s program]
  (let [m (distance-matrix s)]
    (loop [options (frequencies program)
           pos (start-pos s)
           total-steps 0 ]
      (if (empty? options )
        total-steps
        (let [best-option
              (first
               (sort-by (comp - :steps)
                        (for [k (keys options)]
                          (get-in m [pos k]))))]

          (recur
           (v- options (:target best-option) 1)
           (:pos best-option)
           (+ total-steps (:steps best-option))))))))

(assert (= (part-2 s "rybryb") 32))
(assert (= (part-2 s "vrvbvg") 33))

{:part-1
 (part-1 s (str/trim (user/day-input)))
 :part-2
 (part-2 s (str/trim (user/day-input)))}
