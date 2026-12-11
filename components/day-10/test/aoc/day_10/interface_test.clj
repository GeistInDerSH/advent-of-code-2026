(ns aoc.day-10.interface-test
  (:require [aoc.day-10.interface :as day-10]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-10/part-1 (day-10/parse-input part))
                        answer)
    :test   48384
    :part-1 38725779456))

(deftest part-2-test
  (are [part answer] (= (day-10/part-2 (day-10/parse-input part))
                        answer)
    :test   11424
    :part-1 1069376000))
