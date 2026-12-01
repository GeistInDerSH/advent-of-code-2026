(ns aoc.io.core
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:const ^:private parts
  #{:part-1 :part-2 :test :test-1 :test-2 :test-3 :test-4})

(defn read-input-file [day part]
  {:pre  [(integer? day)
          (contains? parts part)]
   :post [(string? %)]}

  (let [file-name (case part
                    :part-1 "part_1.txt"
                    :part-2 "part_2.txt"
                    :test   "test_data.txt"
                    :test-1 "test_data_1.txt"
                    :test-2 "test_data_2.txt"
                    :test-3 "test_data_3.txt"
                    :test-4 "test_data_4.txt")
        path (format "day-%02d/%s" day file-name)]
    (slurp
     (io/resource path))))

(defn read-input-file-lines [day part]
  (-> (read-input-file day part) str/split-lines))

(defn report [day answer-1 answer-2]
  (printf "Day %s Part 1: %s\n" day answer-1)
  (printf "Day %s Part 2: %s\n" day answer-2)
  (flush))
