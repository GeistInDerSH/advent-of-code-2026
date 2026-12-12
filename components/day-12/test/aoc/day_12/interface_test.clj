(ns aoc.day-12.interface-test
  (:require [aoc.day-12.interface :as day-12]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-12/part-1 (day-12/parse-input part))
                        answer)
    :test   19472200
    :part-1 905961868637174))

(deftest part-2-test
  (are [part answer] (= (day-12/part-2 (day-12/parse-input part))
                        answer)
    :test   "Deliver the Supplies!"
    :part-1 "Deliver the Supplies!"))
