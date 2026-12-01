(ns aoc.day-01.interface-test
  (:require [clojure.test :as test :refer [deftest are]]
            [aoc.day-01.interface :as day-01]))

(deftest part-1-test
  (are [part answer] (= (day-01/part-1 part) answer)
    :test   186276
    :part-1 39288496))

(deftest part-2-test
  (are [part answer] (= (day-01/part-2 part) answer)
    :test   193050
    :part-1 102181716))
