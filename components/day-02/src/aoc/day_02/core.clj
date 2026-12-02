(ns aoc.day-02.core
  (:require [aoc.io.interface :as io]
            [clojure.string :as str]))

(def ^:const day 2)
(def ^:private ^:const color-indices
  {\r 0, \o 1, \y 2, \g 3, \b 4, \v 5})
(def ^:private ^:const color-count (count color-indices))

(defn- parse-input [part]
  (mapv color-indices
        (str/trimr
         (io/read-input-file day part))))

(defn- distance-between [c1 c2]
  (inc
   (mod (- c2 (inc c1))
        color-count)))

(defn- measure-distance [current target]
  (+ current (distance-between current target)))

(defn- solver [input]
  (reduce measure-distance 0 input))

(defn part-1 [part]
  (solver (parse-input part)))

(defn part-2 [part]
  (solver
   (sort-by #(distance-between 0 %) >
            (parse-input part))))

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (b/time+ (part-1 :part-1))
  (b/time+ (part-2 :part-1))

  (parse-input :test)

  (part-1 :part-1)
  (part-2 :test-1))
