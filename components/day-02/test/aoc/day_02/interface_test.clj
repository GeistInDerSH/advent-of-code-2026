(ns aoc.day-02.interface-test
  (:require [aoc.day-02.interface :as day-02]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-02/part-1 (day-02/parse-input part))
                        answer)
    :test   16
    :part-1 3337))

(deftest part-2-test
  (are [part answer] (= (day-02/part-2 (day-02/parse-input part))
                        answer)
    :test-1 32
    :part-1 5539))
