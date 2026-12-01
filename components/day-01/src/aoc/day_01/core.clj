(ns aoc.day-01.core
  (:require [aoc.io.interface :as io]))

(def ^:const day 1)

(defn- parse-input [part]
  (map parse-long
       (io/read-input-file-lines day part)))

(defn- solver [input pred]
  (->> input
       frequencies
       (sort-by peek pred)
       (take 3)
       (map first)
       (reduce *)))

(defn part-1 [part]
  (solver (parse-input part) >))

(defn part-2 [part]
  (solver (parse-input part) <))

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))
