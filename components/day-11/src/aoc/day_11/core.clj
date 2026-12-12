(ns aoc.day-11.core
  (:require [aoc.io.interface :as io]
            [clojure.string :as str]))

(def ^:const day 11)

(defn- non-acc-value [lhs rhs]
  (if (= lhs "acc")
    (parse-long rhs)
    (parse-long lhs)))

(defn- parse-equation [line]
  (let [[_ _ lhs op rhs _ if-lhs if-op if-rhs] (str/split line #" ")]
    {:value      (non-acc-value lhs rhs)
     :op         (keyword op)
     :cond-value (when if-op (non-acc-value if-lhs if-rhs))
     :cond-op    (when if-op (keyword if-op))}))

(defn parse-input [part]
  (->> (io/read-input-file-lines day part)
       (mapv parse-equation)))

(defn- run-equation [acc {:keys [op value cond-op cond-value]}]
  (cond
    (and (= cond-op :>)
         (<= acc cond-value)) acc
    (and (= cond-op :<)
         (>= acc cond-value)) acc
    (= op :+) (+ acc value)
    :else (- value acc)))

(defn part-1 [data]
  (reduce run-equation 2026 data))

(defn- merge-chain [chain]
  (reduce (fn [acc [v0 v1 :as v]]
            (if-let [[w0 w1] (peek acc)]
              (if (<= v0 (inc w1))
                (conj (pop acc) [w0 (max w1 v1)])
                (conj acc v))
              (conj acc v)))
          []
          (sort (fn [[a _] [b _]] (Long/compare a b)) chain)))

(defn valid-range? [[lo hi]]
  (<= lo hi))

(defn- inv+ [value [lo hi]]
  [(- lo value) (- hi value)])

(defn- inv- [value [lo hi]]
  [(- value hi) (- value lo)])

(defn- branch< [value [ilo ihi] [lo hi]]
  [[(max lo value) hi]
   [ilo (min ihi (dec value))]])

(defn- branch> [value [ilo ihi] [lo hi]]
  [[lo (min hi value)]
   [(max ilo (inc value)) ihi]])

(defn- run-backwards [ranges {:keys [op value cond-op cond-value]}]
  (let [inv-fn (case op
                 :+ (partial inv+ value)
                 :- (partial inv- value))
        cond-fn (case cond-op
                  nil (fn [v _] [v])
                  :<  (partial branch< cond-value)
                  :>  (partial branch> cond-value))]
    (->> ranges
         (into []
               (comp
                (mapcat (fn [v] (cond-fn (inv-fn v) v)))
                (filter valid-range?)))
         merge-chain)))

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
  (b/time+ ;; 64.04
   (part-2 input))

  (part-2 test-input)
  (part-2 input)
  (part-1 input))
