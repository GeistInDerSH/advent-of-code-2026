(ns aoc.day-03.core
  (:require [aoc.io.interface :as io]))

(def ^:const day 3)

(defn- parse-input [part]
  (let [lines  (io/read-input-file-lines day part)
        height (count lines)
        hashes (into #{}
                     (for [r (range height)
                           c (range height)
                           :let [line (nth lines r)]
                           :when (= \# (nth line c))]
                       [r c]))]
    {:height height
     :hashes hashes
     :points (vec hashes)}))

(defn- square? [hashes row col size]
  (let [row-end (+ row size)
        col-end (+ col size)]
    (and
     (contains? hashes [row-end col])
     (contains? hashes [row col-end])
     (contains? hashes [row-end col-end]))))

(defn part-1 [part]
  (let [{:keys [height hashes points]} (parse-input part)]
    (-> (for [[row col] points
              size (range 1 (inc height))
              :when (square? hashes row col size)]
          1)
        count)))

(defn- rotated-square? [points height row col v-row v-col]
  (let [r1 (+ row v-row)
        c1 (+ col v-col)
        r2 (- row v-col)
        c2 (+ col v-row)
        r3 (- r1 v-col)
        c3 (+ c1 v-row)]
    (and
     (< -1 r1 height)
     (< -1 c1 height)
     (< -1 r2 height)
     (< -1 c2 height)
     (< -1 r3 height)
     (< -1 c3 height)
     (contains? points [r1 c1])
     (contains? points [r2 c2])
     (contains? points [r3 c3]))))

(defn part-2 [part]
  (let [{:keys [points hashes height]} (parse-input part)]
    (->> (for [[row col] points
               v-row (range 1 height)
               v-col (range 0 height)
               :when (rotated-square? hashes height row col v-row v-col)]
           1)
         count)))

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (b/time+ (part-1 :test))
  (b/time+ (part-1 :part-1))
  (b/time+ (part-2 :part-1)))
