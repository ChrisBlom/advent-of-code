(ns adventofcode.2026.day04
  (:require
   [adventofcode.utils :as u]
   [clojure.string :as str]))

(defn parse [s]
  (vec s))

(def exs
  [

"rgbrgbrgbr"
"?rv"
"o??v???y"
"??bg?v??"
"??b?????"
"???"
   ])


(defn state [barcode]
  {:cost 0
   :prev nil
   :program []
   :i 0
   :barcode barcode})

(defn match [barcode program]
  (when (seq program)
    (let [p (cycle program)]
      (if (seq barcode)
        (if (or (= (first barcode) (first p) )
                (= (first barcode) \?))
          (recur (rest barcode)
                 (rest p))
          false)
        true))))

(match "rar?" (cycle "ra"))
(match "r?r?" (cycle "ra"))
(match "r?r?" (cycle "r"))

(match "r?r?" (cycle ""))

;; at every state:
;; match?
;; end program?
(defn next-states [{:keys [cost prev program i barcode]}]
  (when (seq barcode)
    (let [ [h & t] barcode]
      (cond

        ;; does repeating the current program match the remaining barcode?
        ;; -> return state with tag done
        (match barcode program)
        [{:done true
          :cost cost
          :program program}]


        :else
        ;; extend program with current char
        (for [c (case h \? "roygbv" [h])]
          {:cost (+ cost (if (= c prev) 0 1))
           :program (conj program c)
           :barcode (rest barcode)
           :done (empty? (rest barcode))
           }) )
      )))


(next-states (state "rrr"))

(mapcat next-states (mapcat next-states (next-states (state "rrr"))))
(mapcat next-states (mapcat next-states (next-states (state "rr?"))))
(mapcat next-states (mapcat next-states (next-states (state "rgrg"))))

(mapcat next-states (mapcat next-states (next-states (state "rgb"))))



(defn shortest [barcode]
  (loop [ [s & t] [(state barcode)]
         seen #{}
         best nil]
    (cond
      (not s) best
;;      (seen s) (recur t seen best)

      (> (:cost s) (:cost best Long/MAX_VALUE))
      (recur (concat t (next-states s))
             (conj seen s)
             best)


      (:done s)
      (recur (concat t (next-states s))
             (conj seen s)
             (if (< (:cost s) (:cost best Long/MAX_VALUE))
               s
               best))
      :else
      (recur (concat t (next-states s))
             (conj seen s)
             best)
      )))

(defn merge-instruction [ a b]
  (cond
    (= \? a) b
    (= \? b) a
    (= a b ) b))

(defn map-while
  ([f xs] (map-while f xs '()))
  ([f xs res]
   (if (seq xs)
     (if-let [h (f (first xs))]
       (map-while f (rest xs) (conj res h)))
     res)))

(defn part-2 [in]
  (count
   (first
    (remove nil?
            (for [i (range 1 (count in))]
              (map-while
               (fn [xs] (reduce merge-instruction xs))
               (apply map vector
                      (partition i in))))))))


(part-2  "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r" )

(part-2 (str/join (str/split-lines  (str/trim (user/day-input)))))
