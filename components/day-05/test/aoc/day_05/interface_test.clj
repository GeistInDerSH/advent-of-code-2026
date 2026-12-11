(ns aoc.day-05.interface-test
  (:require [aoc.day-05.interface :as day-05]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-05/part-1 (day-05/parse-input part))
                        answer)
    :test   4268
    :part-1 23141))

(deftest part-2-test
  (are [part answer] (= (day-05/part-2 (day-05/parse-input part))
                        answer)
    :test   35332647
    :part-1 40354128))
