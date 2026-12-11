(ns aoc.day-06.interface-test
  (:require [aoc.day-06.interface :as day-06]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-06/part-1 (day-06/parse-input part))
                        answer)
    :test   6
    :part-1 1538))

(deftest part-2-test
  (are [part answer] (= (day-06/part-2 (day-06/parse-input part))
                        answer)
    :test   "12,22"
    :part-1 "43,38"))
