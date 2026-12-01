(ns aoc.io.core
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:const ^:private parts
  #{:part-1 :part-2 :test :test-1 :test-2 :test-3 :test-4})

(def ^:const ^:private file-name
  {:part-1 "part_1.txt"
   :part-2 "part_2.txt"
   :test   "test_data.txt"
   :test-1 "test_data_1.txt"
   :test-2 "test_data_2.txt"
   :test-3 "test_data_3.txt"
   :test-4 "test_data_4.txt"})

(defn- file-path [day part]
  (format "day-%02d/%s" day (get file-name part)))

(defn read-input-file [day part]
  {:pre  [(integer? day)
          (contains? parts part)]
   :post [(string? %)]}
  (slurp
   (io/resource
    (file-path day part))))

(defn read-input-file-lines [day part]
  (str/split-lines
   (read-input-file day part)))

(defn report [day answer-1 answer-2]
  (printf "Day %s Part 1: %s\n" day answer-1)
  (printf "Day %s Part 2: %s\n" day answer-2)
  (flush))
