(ns aoc.day-01.interface-test
  (:require [clojure.test :as test :refer [deftest are]]
            [aoc.day-01.interface :as day-01]))

(deftest part-1-test
  (are [part answer] (= (day-01/part-1 part) answer)
    :test   nil
    :part-1 nil))

(deftest part-2-test
  (are [part answer] (= (day-01/part-2 part) answer)
    :test   nil
    :part-1 nil))
