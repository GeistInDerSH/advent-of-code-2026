(ns aoc.day-11.core
  (:require [aoc.io.interface :as io]
            [clojure.string :as str]))

(def ^:const day 11)

(def ^:const ^:private fn-lookup
  {"<" <
   ">" >
   "+" +
   "-" -})

(defn- lookup [m value]
  (if (= "acc" value)
    m
    (parse-long value)))

(defn- run
  ([m {:keys [op lhs rhs]}]
   (run m op lhs rhs))
  ([m op lhs rhs]
   ((fn-lookup op) (lookup m lhs) (lookup m rhs))))

(defn- parse-equation [line]
  (let [[target _ lhs op rhs _ if-lhs if-op if-rhs] (str/split line #" ")]
    {:target  target
     :lhs     lhs
     :rhs     rhs
     :op      op
     :if-func {:lhs if-lhs
               :op  if-op
               :rhs if-rhs}}))

(defn- has-cond?
  ([{:keys [op lhs rhs]}]
   (has-cond? op lhs rhs))
  ([op lhs rhs]
   (and
    (some? lhs)
    (some? rhs)
    (some? (fn-lookup op)))))

(defn- skip? [m func]
  (and
   (has-cond? func)
   (not (run m func))))

(defn- run-equation [m {:keys [if-func] :as func}]
  (if (skip? m if-func)
    m
    (run m func)))

(defn parse-input [part]
  (->> (io/read-input-file-lines day part)
       (mapv parse-equation)))

(defn part-1 [data]
  (reduce run-equation 2026 data))

(defn- merge-chain [chain]
  (let [chain        (vec (sort-by first chain))
        [win chain'] (reduce (fn [[w coll] [v0 v1]]
                               (let [w1 (get-in coll [w 1])
                                     w' (inc w)]
                                 (if (<= v0 (inc w1))
                                   [w  (assoc-in coll [w 1] (max w1 v1))]
                                   [w' (assoc coll w' [v0 v1])])))
                             [0 chain]
                             (drop 1 chain))]
    (->> chain' (take (inc win)) vec)))

(defn- non-acc-value [lhs rhs]
  (if (= lhs "acc")
    (parse-long rhs)
    (parse-long lhs)))

(defn- find-inverse [s {:keys [op lhs rhs]}]
  (let [v (non-acc-value lhs rhs)
        f (if (= op "+")
            (fn [[r0 r1]] [(- r0 v) (- r1 v)])
            (fn [[r0 r1]] [(- v r1) (- v r0)]))]
    (reduce (fn [coll v] (conj coll (f v)))
            []
            s)))

(defn- reducer-fns [{:keys [op lhs rhs]}]
  (let [v    (non-acc-value lhs rhs)
        lt?  (= op "<")
        sf   (if lt?
               (fn [coll [lo hi]]
                 (if (>= hi v)
                   (conj coll [(max lo v) hi])
                   coll))
               (fn [coll [lo hi]]
                 (if (<= lo v)
                   (conj coll [lo (min hi v)])
                   coll)))
        invf (if lt?
               (fn [coll [lo hi]]
                 (if (< lo v)
                   (conj coll [lo (min (dec v) hi)])
                   coll))
               (fn [coll [lo hi]]
                 (if (> hi v)
                   (conj coll [(max lo (inc v)) hi])
                   coll)))]
    [sf invf]))

(defn- run-backwards-cond [s func inv]
  (let [[sf invf] (reducer-fns func)]
    (as-> [] out
      (reduce sf   out s)
      (reduce invf out inv)
      (merge-chain out))))

(defn- run-backwards [s {:keys [if-func] :as func}]
  (let [inv (find-inverse s func)]
    (if (has-cond? if-func)
      (run-backwards-cond s if-func inv)
      inv)))

(defn part-2 [data]
  (->> data
       reverse
       (reduce run-backwards [[2026 2026]])
       (reduce (fn [n [a b]] (+ n (- b a) 1)) 0)))

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (def test-input (parse-input :test))
  (def input (parse-input :part-1))

  (parse-input :test)

  (b/time+ ;; 10.94 us
   (part-1 input))
  (b/time+ ;; 149.29 ms
   (part-2 input))

  (part-2 test-input)
  (part-2 input)
  (part-1 input))
