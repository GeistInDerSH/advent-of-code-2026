(ns aoc.day-04.core
  (:require [aoc.io.interface :as io]
            [clojure.string :as str]))

(def ^:const day 4)

(defn- parse-input [part]
  (io/read-input-file-lines day part))

(defn- valid-group-size? [size line]
  (let [n (count line)
        color-bin (object-array size)]
    (loop [index 0
           mod-index 0]
      (if (>= index n)
        true
        (let [ch (nth line index)
              next-idx (inc index)
              next-mod-idx (if (= (inc mod-index) size)
                             0
                             (inc mod-index))]
          (if (= ch \?)
            (recur next-idx next-mod-idx)
            ;; Check if the color has already been seen.
            ;; If so or the position hasn't been set, we can continue,
            ;; otherwise bail out early
            (let [existing (aget color-bin mod-index)]
              (if (or (nil? existing)
                      (= existing ch))
                (do (aset color-bin mod-index ch)
                    (recur next-idx next-mod-idx))
                false))))))))

(defn- solver [line]
  (let [n (count line)]
    (loop [group-size 1]
      (cond
        (> group-size n) 0
        (valid-group-size? group-size line) group-size
        :else (recur (inc group-size))))))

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
   (part-2 :part-1))
  (crit/quick-bench (part-2 :part-1))

  (map #(apply str %) (partitionv-all 3 "rgbrgbr")))
