(ns aoc.bench.interface
  (:require [aoc.bench.core :as core]
            [aoc.bench.runner :as runner]))

(defn heap []
  (core/heap))

(defmacro time+ [?duration-in-ms & body]
  `(core/time+ ~?duration-in-ms ~@body))

(defmacro perf-tools []
  `(core/perf-tools))

(defn bench
  "The bench function allows for benchmarking of the
   different parts for a given day.

   If no arguments are given, the current namespace is used.

   ## opts
   | Key         | default | Description                                    |
   |-------------|---------|------------------------------------------------|
   | :part-1?    | true    | if `part-1` should be run                      |
   | :part-2?    | true    | if `part-2` should be run                      |
   | :input-part | :part-1 | what data should be using as input for testing |"
  ([]
   (runner/bench))
  ([name-space]
   (runner/bench name-space))
  ([name-space opts]
   (runner/bench name-space opts)))
