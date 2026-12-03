(ns aoc.solutions.core
  (:gen-class)
  (:require [aoc.day-01.interface :as day-1]
            [aoc.day-02.interface :as day-2]
            [aoc.day-03.interface :as day-3]))

(defn -main [& _]
  (day-1/solve :part-1)
  (day-2/solve :part-1)
  (day-3/solve :part-1))

