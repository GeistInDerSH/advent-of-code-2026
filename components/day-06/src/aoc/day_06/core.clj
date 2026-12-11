(ns aoc.day-06.core
  (:require [aoc.io.interface :as io]
            [clojure.math :as math]
            [clojure.string :as str])
  (:import
   (clojure.lang PersistentQueue)))

(def ^:const day 6)

(defn parse-input [part]
  (->> (io/read-input-file-lines day part)
       (map #(re-seq #"\d+" %))
       (map #(map parse-long %))
       (reduce (fn [coll [k & vs]]
                 (let [coll' (assoc coll k (apply conj
                                                  (get coll k #{})
                                                  (into #{} vs)))]
                   (reduce (fn [c v]
                             (assoc c v (conj (get c v #{}) k)))
                           coll'
                           vs)))
               {})))

(defn- corners [m]
  (filterv #(= 2 (count (peek %))) m))

(defn- bfs [connections]
  (let [corner-idx (map first (corners connections))]
    (loop [seen  (into [] (map (fn [k] #{k})) corner-idx)
           queue (reduce (fn [q [i k]] (conj q [k i 0]))
                         PersistentQueue/EMPTY
                         (map-indexed vector corner-idx))
           steps (into {}
                       (map (fn [k] [k [0 0 0 0]]))
                       (keys connections))]
      (if (seq queue)
        (let [[k idx dist] (first queue)
              neighbors (connections k)
              steps'    (assoc-in steps [k idx] dist)
              seen'     (update seen idx into neighbors)
              queue'    (reduce (fn [q n] (conj q [n idx (inc dist)]))
                                (pop queue)
                                (filter (complement (nth seen idx))
                                        neighbors))]
          (recur seen' queue' steps'))
        steps))))

(defn part-1 [data]
  (->> (bfs data)
       (map (fn [[k v]] [k (set v)]))
       (keep (fn [[k v]]
               (when (= 1 (count v))
                 [k v])))
       ffirst))

(defn- taxi-dist [l r]
  (abs (- l r)))

(defn- corner-points [[row col] dist]
  (for [x (range (- row dist) (inc (+ row dist)))
        :let [dx (taxi-dist x row)]
        y (distinct [(+ (- col dist) dx)
                     (- (+ col dist) dx)])]
    [x y]))

(defn- possible-corners-for-i [points point-distances i]
  (->> (mapcat (fn [[j [row col]]]
                 (corner-points [row col]
                                (get-in point-distances [(inc j) i])))
               (map-indexed vector points))
       frequencies
       (filter (fn [[_ n]] (= 3 n)))
       (map (fn [[pt _]] [pt i]))))

(defn- possible-corners [points point-distances]
  (->> (range 4)
       (mapcat #(possible-corners-for-i points point-distances %))
       (into {})))

(defn- find-square [candidates width]
  (first
   (for [[[p0 c0] i] candidates
         :let [p1 [(+ p0 width -1) c0]
               p2 [p0 (+ c0 width -1)]
               p3 [(+ p0 width -1) (+ c0 width -1)]
               c1 (candidates p1)
               c2 (candidates p2)
               c3 (candidates p3)]
         :when (and c1 c2 c3)]
     (->> [[[p0 c0] i]
           [p1      c1]
           [p2      c2]
           [p3      c3]]
          (sort-by peek <)
          (map first)))))

(defn- find-target-coordinates [corner target]
  (let [row-min (apply min (map first corner))
        row-max (apply max (map first corner))
        col-min (apply min (map peek corner))
        col-max (apply max (map peek corner))]
    (->>  (for [row (range row-min (inc row-max))
                col (range col-min (inc col-max))
                i   (range 4)
                :let [ds (get target i)
                      [l r] (nth corner i)
                      dm (+ (taxi-dist l row)
                            (taxi-dist r col))]
                :while (= ds dm)]
            [row col])
          frequencies
          (apply max-key #(peek %))
          first
          (str/join ","))))

(def ^:const ^:private test-coordinates
  [[11 20] [10 22] [12 20]])
(def ^:const ^:private puzzle-coordinates
  [[47 30] [29 59] [56 35]])
(def ^:const ^:private test-target
  7)
(def ^:const ^:private puzzle-target
  2026)

(defn part-2 [data]
  (let [point-distances (bfs data)
        [points target] (if (= 9 (count data))
                          [test-coordinates test-target]
                          [puzzle-coordinates puzzle-target])
        candidates (possible-corners points point-distances)
        width      (int (math/sqrt (count data)))
        square     (find-square candidates width)]
    (find-target-coordinates square (point-distances target))))

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (->> (parse-input :part-1)
       (filter #(= 2 (count (peek %))))
       (map first))

  (def input (parse-input :part-1))
  (def test-input (parse-input :test))
  test-input

  (parse-input test-input)
  (b/time+ (part-1 input))
  (b/time+ (part-1 test-input))
  (b/time+ (part-2 input))

  (part-2 input)
  (part-2 test-input)

  (part-2 test-input)
  (b/time+ (part-1 input)))
