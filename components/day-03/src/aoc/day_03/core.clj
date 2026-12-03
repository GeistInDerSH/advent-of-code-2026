(ns aoc.day-03.core
  (:require [aoc.io.interface :as io]))

(def ^:const day 3)

(defn- parse-input [part]
  (io/read-input-file-lines day part))

(defn- octothorp? [lines row col]
  (= \# (nth (nth lines row) col)))

(defn- square? [lines height row col size]
  (let [row-end (+ row size)
        col-end (+ col size)]
    (and
     (< row-end height)
     (< col-end height)
     (octothorp? lines row col)
     (octothorp? lines row-end col)
     (octothorp? lines row col-end)
     (octothorp? lines row-end col-end))))

(defn part-1 [part]
  (let [lines  (parse-input part)
        height (count lines)]
    (-> (for [row (range height)
              col (range height)
              size (range 1 (inc height))
              :when (square? lines height row col size)]
          1)
        count)))

(defn- rotated-square? [lines height row col v-row v-col]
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
     (octothorp? lines row col)
     (octothorp? lines r1 c1)
     (octothorp? lines r2 c2)
     (octothorp? lines r3 c3))))

(defn part-2 [part]
  (let [lines  (parse-input part)
        height (count lines)]
    (-> (for [row (range height)
              col (range height)
              v-row (range 1 height)
              v-col (range 0 height)
              :when (rotated-square? lines height row col v-row v-col)]
          1)
        count)))

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))
