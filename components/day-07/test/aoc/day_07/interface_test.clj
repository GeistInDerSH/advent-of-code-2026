(ns aoc.day-07.interface-test
  (:require [aoc.day-07.interface :as day-07]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-07/part-1 (day-07/parse-input part))
                        answer)
    :test   "10185,13797"
    :part-1 "15512,14274"))

(deftest part-2-test
  (are [part answer] (= (day-07/part-2 (day-07/parse-input part))
                        answer)
    :test   "0,0"
    :part-1 "12187,14041"))
