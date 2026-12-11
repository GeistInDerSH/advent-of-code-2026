(ns aoc.day-02.interface
  (:require [aoc.day-02.core :as core]))

(defn parse-input [part]
  (core/parse-input part))

(defn part-1 [data]
  (core/part-1 data))

(defn part-2 [data]
  (core/part-2 data))

(defn solve [part]
  (core/solve part))

(comment
  (solve :test))
