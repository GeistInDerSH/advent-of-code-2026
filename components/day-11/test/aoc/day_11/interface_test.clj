(ns aoc.day-11.interface-test
  (:require [aoc.day-11.interface :as day-11]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-11/part-1 (day-11/parse-input part))
                        answer)
    :test   3545
    :part-1 309390566))

(deftest part-2-test
  (are [part answer] (= (day-11/part-2 (day-11/parse-input part))
                        answer)
    :test   40
    :part-1 235077761236140))
