(ns aoc.solutions.core
  (:gen-class)
  (:require [aoc.day-01.interface :as day-1]
            [aoc.day-02.interface :as day-2]
            [aoc.day-03.interface :as day-3]
            [aoc.day-04.interface :as day-4]
            [aoc.day-05.interface :as day-5]
            [aoc.day-06.interface :as day-6]
            [aoc.day-07.interface :as day-7]
            [aoc.day-08.interface :as day-8]
            [aoc.day-09.interface :as day-9]
            [aoc.day-10.interface :as day-10]
            [aoc.day-11.interface :as day-11]
            [aoc.day-12.interface :as day-12]))
(defn -main [& _]
  (day-1/solve :part-1)
  (day-2/solve :part-1)
  (day-3/solve :part-1)
  (day-4/solve :part-1)
  (day-5/solve :part-1)
  (day-6/solve :part-1)
  (day-7/solve :part-1)
  (day-8/solve :part-1)
  (day-9/solve :part-1)
  (day-10/solve :part-1)
  (day-11/solve :part-1)
  (day-12/solve :part-1))

