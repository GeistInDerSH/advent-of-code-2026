(ns aoc.day-04.core
  (:require [aoc.io.interface :as io]
            [clojure.string :as str]))

(def ^:const day 4)

(defn- parse-input [part]
  (io/read-input-file-lines day part))

(defn- group-colors-by-index [n coll]
  (reduce (fn [ret [idx ch]]
            (let [k (mod idx n)
                  v ch]
              (assoc ret k (conj (get ret k #{}) v))))
          {}
          coll))

(defn- single-color-pattern? [x]
  (let [n (count x)
        max-count (if (x \?) 2 1)]
    (<= n max-count)))

(defn- solver [line]
  (let [indexed (map-indexed vector line)]
    (->> (range 1 (inc (count line)))
         (map (fn [group-size]
                (vals (group-colors-by-index group-size indexed))))
         (filter #(every? single-color-pattern? %))
         first
         count)))

(defn part-1 [part]
  (let [input (parse-input part)]
    (reduce + (map solver input))))

(defn part-2 [part]
  (let [input   (parse-input part)
        barcode (str/join "" input)]
    (solver barcode)))

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (prof/serve-ui 8080)

  (parse-input :test)
  (part-1 :test)
  (crit/quick-bench (part-1 :part-1))
  (prof/profile
   (part-2 :test))
  (crit/quick-bench (part-2 :part-1))

  (map #(apply str %) (partitionv-all 3 "rgbrgbr")))
