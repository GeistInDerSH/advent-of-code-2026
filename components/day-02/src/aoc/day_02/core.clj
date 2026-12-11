(ns aoc.day-02.core
  (:require [aoc.io.interface :as io]
            [clojure.string :as str]))

(def ^:const day 2)
(def ^:private ^:const color-indices
  {\r 0, \o 1, \y 2, \g 3, \b 4, \v 5})
(def ^:private ^:const color-count (count color-indices))

(defn parse-input [part]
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

(defn part-1 [data]
  (solver data))

(defn part-2 [data]
  (solver
   (sort-by #(distance-between 0 %) >
            data)))

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (def input (parse-input :part-1))

  (b/time+ (part-1 input))
  (b/time+ (part-2 input))

  (parse-input :test)

  (part-1 input)
  (part-2 input))
