(ns aoc.day-08.interface-test
  (:require [aoc.day-08.interface :as day-08]
            [clojure.test :as test :refer [deftest are]]))

(deftest part-1-test
  (are [part answer] (= (day-08/part-1 (day-08/parse-input part))
                        answer)
    :test   "dceacbed"
    :part-1 "nscnkhscmqkhsjsc"))

(deftest part-2-test
  (are [part answer] (= (day-08/part-2 (day-08/parse-input part))
                        answer)
    :test   "edebcaac"
    :part-1 "hcsjnmqkkncmqkhs"))
