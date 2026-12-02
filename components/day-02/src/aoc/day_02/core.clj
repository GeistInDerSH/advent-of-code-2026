(ns aoc.day-02.core
  (:require [aoc.io.interface :as io]
            [clojure.string :as str]))

(def ^:const day 2)

(defn- parse-input [part]
  (str/trimr (io/read-input-file day part)))

(def ^:private pattern
  (cycle (vec "roygbv")))

(defn- distance-between
  "Get the distance between two characters in the pattern."
  [c1 c2]
  (if (= c1 c2)
    6
    (count
     (take-while #(not= c2 %)
                 (drop-while #(not= c1 %)
                             (cycle pattern))))))

(defn part-1
  ([part]
   (let [input (parse-input part)]
     (loop [offset  0
            instr   (seq input)
            current \r]
       (if-let [head (first instr)]
         (let [next-offset (distance-between current head)]
           (recur (+ offset next-offset) (next instr) head))
         offset)))))

(defn- next-farthest
  "Find the next farthest color character, and the distance
   from the current color within the given map."
  [m current]
  (apply max-key val
         (into {}
               (map (fn [c]
                      {c (distance-between current c)}))
               (keys m))))

(defn- frequencies-with-hops
  "Counts the frequencies of each color, when accounting
   for the fact you need to transition between colors.
   Transitioning decrements all non 'r' colors by 1."
  [input]
  (let [f (frequencies input)
        k (keys f)]
    (reduce (fn [coll k]
              (if (= k \r)
                coll
                (update coll k dec)))
            f
            k)))

(defn part-2 [part]
  (let [input (parse-input part)]
    (loop [freq     (frequencies-with-hops input)
           distance 0
           current  \r]
      (if (seq freq)
        (let [new-distance (* 6 (get freq current))
              new-freq     (dissoc freq current)]
          (if (seq new-freq)
            (let [next-sym (next-farthest new-freq current)]
              (recur (dissoc freq current)
                     (+ distance new-distance (val next-sym))
                     (key next-sym)))
            (+ distance new-distance)))
        distance))))

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (b/time+ (part-1 :part-1))
  (b/time+ (part-2 :part-1))

  (parse-input :test)

  (part-1 :part-1)
  (part-2 :test-1))
