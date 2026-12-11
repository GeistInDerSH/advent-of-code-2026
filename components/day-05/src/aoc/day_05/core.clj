(ns aoc.day-05.core
  (:require [aoc.io.interface :as io]
            [clojure.math.combinatorics :as combo]
            [clojure.string :as str]))

(def ^:const day 5)

(defn- instr->fn [instr]
  (if (str/includes? instr "->")
    (let [[old-val new-val] (str/split instr #"->")
          pattern           (re-pattern old-val)]
      (fn [s]
        (str/replace s pattern new-val)))
    (case (first instr)
      \b (fn [s] (subs s 0 (dec (count s))))
      \o (fn [s] (Integer/toString (parse-long s) 8))
      \* (let [mul (parse-long (subs instr 1))]
           (fn [s]
             (str (* (parse-long s) mul))))
      \/ (let [div (parse-long (subs instr 1))]
           (fn [s]
             (str (quot (parse-long s) div))))
      (\0 \1 \2 \3 \4 \5 \6 \7 \8 \9) (fn [s]
                                        (if (= s "0")
                                          instr
                                          (str s instr))))))

(defn parse-input [part]
  (as-> (io/read-input-file day part) input
    (str/trimr input)
    (str/split input #" ")
    (map #(str/replace % #"[\[\]]" "") input)
    (map instr->fn input)
    (vec input)))

(defn- apply-to [fns]
  (try
    (reduce (fn [s f] (f s)) "0" fns)
    (catch Exception _ "0")))

(defn- sum-vals [coll]
  (reduce (fn [s v]
            (+ s (or (parse-long v) 0)))
          0
          coll))

(defn part-1 [data]
  (as-> data data
    (combo/selections data 3)
    (map apply-to data)
    (distinct data)
    (sum-vals data)))

(defn part-2 [fns]
  (loop [queue (map (partial vector "0") fns)
         seen  #{"0"}]
    (if-let [[s f] (first queue)]
      (let [next-queue     (next queue)
            [queue' seen'] (let [v (try (f s) (catch Exception _ "0"))]
                             (if (or (> (count v) 4)
                                     (seen v))
                               [next-queue seen]
                               [(into next-queue
                                      (map (partial vector v))
                                      fns)
                                (conj seen v)]))]
        (recur queue' seen'))
      (sum-vals seen))))

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (def input (parse-input :part-1))

  (crit/quick-bench
   (part-1 input))
  (crit/quick-bench
   (part-2 input))

  (b/time+ (part-1 input))
  (b/time+ (part-2 input)))
