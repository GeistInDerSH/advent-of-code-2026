(ns aoc.io.interface
  (:require [aoc.io.core :as core]))

(defn read-input-file [day part]
  (core/read-input-file day part))

(defn read-input-file-lines [day part]
  (core/read-input-file-lines day part))

(defn report [day answer-1 answer-2]
  (core/report day answer-1 answer-2))
