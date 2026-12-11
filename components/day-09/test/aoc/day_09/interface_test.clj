(ns aoc.day-09.interface-test
  (:require [aoc.day-09.interface :as day-09]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-09/part-1 (day-09/parse-input part))
                        answer)
    :test   290521
    :test-1 50104
    :test-2 1853455
    :part-1 8020142987))

(deftest part-2-test
  (are [part answer] (= (day-09/part-2 (day-09/parse-input part))
                        answer)
    :test   662985
    :test-1 50104
    :test-2 2663193
    :part-1 8785514260))
