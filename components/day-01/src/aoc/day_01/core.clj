(ns aoc.day-01.core
  (:require [aoc.io.interface :as io]))

(def ^:const day 1)

(defn parse-input [part]
  (map parse-long
       (io/read-input-file-lines day part)))

(defn- solver [input pred]
  (->> input
       frequencies
       (sort-by peek pred)
       (take 3)
       (map first)
       (reduce *)))

(defn part-1 [data]
  (solver data >))

(defn part-2 [data]
  (solver data <))

(defn solve [part]
  (let [input (parse-input part)]
    (io/report day (part-1 input) (part-2 input))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (def input (parse-input :part-1))
  (b/time+ (solver input >))

  (b/time+ (part-1 input))
  (b/time+ (part-2 input)))
