(ns aoc.day-01.core
  (:require [aoc.io.interface :as io]))

(def ^:const day 1)

(defn- parse-input [part]
  (io/read-input-file day part))

(defn part-1 [part])

(defn part-2 [part])

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))
