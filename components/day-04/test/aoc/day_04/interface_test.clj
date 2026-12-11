(ns aoc.day-04.interface-test
  (:require [aoc.day-04.interface :as day-04]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-04/part-1 (day-04/parse-input part))
                        answer)
    :test   16
    :part-1 7924))

(deftest part-2-test
  (are [part answer] (= (day-04/part-2 (day-04/parse-input part))
                        answer)
    :test-1 16
    :part-1 1872))
