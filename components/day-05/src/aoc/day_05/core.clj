(ns aoc.day-05.core
  (:require [aoc.io.interface :as io]
            [clojure.math.combinatorics :as combo]
            [clojure.string :as str]))

(def ^:const day 5)

(defn- instr->fn [instr]
  (cond
    (= instr "bksp")
    (fn [s] (subs s 0 (dec (count s))))

    (= instr "oct")
    (fn [s] (Integer/toString (parse-long s) 8))

    (str/starts-with? instr "*")
    (let [mul (parse-long (subs instr 1))]
      (fn [s]
        (str
         (* (parse-long s)
            mul))))

    (str/starts-with? instr "/")
    (let [div (parse-long (subs instr 1))]
      (fn [s]
        (str
         (quot (parse-long s)
               div))))

    (str/includes? instr "->")
    (let [[old-val new-val] (str/split instr #"->")]
      #(str/replace % (re-pattern old-val) new-val))

    :else
    (fn [s]
      (if (= s "0")
        instr
        (str s instr)))))

(defn- parse-input [part]
  (as-> (io/read-input-file day part) input
    (str/trimr input)
    (str/split input #" ")
    (map #(str/replace % #"[\[\]]" "") input)
    (map instr->fn input)
    (vec input)))

(defn- apply-to [state fns]
  (try
    (reduce (fn [s f] (f s))
            state
            fns)
    (catch Exception _ "")))

(defn- sum-vals [coll]
  (reduce (fn [s v]
            (try
              (+ s (parse-long v))
              (catch Exception _ s)))
          0
          coll))

(defn part-1 [part]
  (as-> (parse-input part) data
    (combo/selections data 3)
    (map #(apply-to "0" %) data)
    (distinct data)
    (sum-vals data)))

(defn part-2 [part]
  (let [fns        (parse-input part)
        max-digits 4]
    (loop [queue (map (partial vector "0") fns)
           seen #{"0"}]
      (if-let [[s f] (first queue)]
        (let [next-queue (next queue)
              [queue' seen'] (try
                               (let [v (f s)]
                                 (if (or (seen v)
                                         (> (count v) max-digits))
                                   [next-queue seen]
                                   [(apply conj
                                           next-queue
                                           (mapv (partial vector v) fns))
                                    (conj seen v)]))
                               (catch Exception _
                                 [next-queue seen]))]
          (recur queue' seen'))
        (sum-vals seen)))))

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))

(mapv (partial vector 1) (range 5 10))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (crit/quick-bench
   (part-1 :part-1))
  (crit/quick-bench
   (part-2 :part-1))

  (b/time+ (part-1 :part-1))
  (b/time+ (part-2 :part-1)))
