(ns aoc.day-08.core
  (:require [aoc.io.interface :as io]
            [clojure.math :as math]
            [clojure.string :as str]))

(def ^:const day 8)

(defn parse-input [part]
  (let [[seed start len] (mapv (fn [line]
                                 (peek (str/split line #" ")))
                               (io/read-input-file-lines day part))]
    {:seed   seed
     :start  (parse-long start)
     :length (parse-long len)}))

(defn- isqrt [n]
  (long (math/sqrt n)))

(defn- ceil-div [n d]
  (quot (inc n) d))

(defn- positional-char [seed position]
  (let [size (count seed)]
    (loop [position position]
      (if (>= position size)
        (let [distance     (- position size)
              cycle-number (ceil-div (isqrt (inc (* 8 distance)))
                                     2)
              offset       (- distance
                              (quot (* cycle-number (dec cycle-number))
                                    2))
              position'    (- (* 2 cycle-number) 2 offset)]
          (recur position'))
        (nth seed position)))))

(defn- solver [{:keys [seed start length]}]
  (let [min-length (+ start length)]
    (->> (range (dec start) (dec min-length))
         (map (partial positional-char seed))
         (apply str))))

(defn part-1 [data]
  (solver data))

(defn part-2 [data]
  (-> data
      (update :start + 100000000000000)
      solver))

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (def input (parse-input :part-1))
  (def test-input (parse-input :test))

  (part-1 test-input)
  (b/time+ (part-1 input))
  (b/time+ (part-1 input))

  (b/time+ (parse-input :part-1)))
