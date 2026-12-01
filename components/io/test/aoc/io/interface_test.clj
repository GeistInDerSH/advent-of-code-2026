(ns aoc.io.interface-test
  (:require [aoc.io.interface :as io]
            [clojure.test :as test :refer [deftest is testing]]))

(deftest report-test
  (testing "output contains day number and answer"
    (is (= (str "Day 0 Part 1: ans-1\n"
                "Day 0 Part 2: ans-2\n")
           (with-out-str (io/report 0 "ans-1" "ans-2"))))))
