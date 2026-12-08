(ns aoc.day-08.core
  (:require [aoc.io.interface :as io]
            [clojure.math :as math]
            [clojure.string :as str]))

(def ^:const day 8)

(defn- parse-input [part]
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

(defn part-1 [part]
  (-> (parse-input part)
      solver))

(defn part-2 [part]
  (-> (parse-input part)
      (update :start + 100000000000000)
      solver))

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (part-1 :test)
  (b/time+ (part-1 :part-1))
  (b/time+ (part-1 :part-1))

  (b/time+ (parse-input :part-1)))
