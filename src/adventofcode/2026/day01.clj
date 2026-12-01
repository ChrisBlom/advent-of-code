(ns adventofcode.2026.day01
  (:require
   [clojure.math :as m]
   [adventofcode.utils :as u]
   [clojure.string :as str]))


(def example [57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76])

(defn part-1 [vs]
  (reduce * (map key (take 3 (sort-by (comp - val) (frequencies vs))))))


(defn part-2 [vs]
  (reduce * (map key (take 3 (sort-by val (frequencies vs))))))

(assert (= 186276 (part-1 example)))

(part-1 (map read-string (str/split-lines (user/day-input))) )

(part-2 (map read-string (str/split-lines (user/day-input))) )
