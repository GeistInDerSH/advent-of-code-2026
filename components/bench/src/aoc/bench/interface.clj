(ns aoc.bench.interface
  (:require [aoc.bench.core :as core]))

(defn heap []
  (core/heap))

(defmacro time+ [?duration-in-ms & body]
  `(core/time+ ~?duration-in-ms ~@body))

(defmacro perf-tools []
  `(core/perf-tools))
