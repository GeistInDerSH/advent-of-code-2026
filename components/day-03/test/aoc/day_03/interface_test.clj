(ns aoc.day-03.interface-test
  (:require [aoc.day-03.interface :as day-03]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-03/part-1 (day-03/parse-input part))
                        answer)
    :test   30
    :part-1 264))

(deftest part-2-test
  (are [part answer] (= (day-03/part-2 (day-03/parse-input part))
                        answer)
    :test-1 1
    :part-1 941))
