(ns aoc.day-06.core
  (:require [aoc.io.interface :as io]
            [clojure.math :as math]
            [clojure.string :as str]))

(def ^:const day 6)

(defn- parse-input [part]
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
    (loop [seen  (into {} (map-indexed (fn [i k] [i #{k}])) corner-idx)
           queue (vec (map-indexed (fn [i k] [k i 0]) corner-idx))
           steps (into {}
                       (map (fn [k] [k [0 0 0 0]]))
                       (keys connections))]
      (if-let [[k idx dist] (first queue)]
        (let [steps' (assoc-in steps [k idx] dist)
              seen'  (update seen idx (fn [s]
                                        (apply conj s (connections k))))
              queue' (reduce (fn [q n]
                               (conj q [n idx (inc dist)]))
                             (subvec queue 1)
                             (filter (complement (seen idx))
                                     (connections k)))]
          (recur seen' queue' steps'))
        steps))))

(defn part-1 [part]
  (let [input (parse-input part)
        point-distances (bfs input)]
    (->> point-distances
         (map (fn [[k v]] [k (set v)]))
         (keep (fn [[k v]]
                 (when (= 1 (count v))
                   [k v])))
         ffirst)))

(defn- taxi-dist [l r]
  (abs (- l r)))

(defn- possible-corners-for-i [points point-distances i]
  (->> (map-indexed vector points)
       (reduce (fn [candidates [j [row col]]]
                 (let [dist   (get-in point-distances [(inc j) i])
                       top    (- col dist)
                       bottom (+ col dist)]
                   (reduce (fn [c' x]
                             (let [dx  (taxi-dist x row)
                                   y1  (+ top dx)
                                   y2  (- bottom dx)
                                   c'' (update c' [x y1] (fnil inc 0))]
                               (if (= y1 y2)
                                 c''
                                 (update c'' [x y2] (fnil inc 0)))))
                           candidates
                           (range (- row dist)
                                  (inc (+ row dist))))))
               {})
       (filter #(= 3 (peek %)))
       (map (fn [[k _]] [k i]))))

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

(defn part-2 [part]
  (let [input (parse-input part)
        point-distances (bfs input)
        points (if (= :test part)
                 [[11 20] [10 22] [12 20]]
                 [[47 30] [29 59] [56 35]])
        target (if (= :test part) 7 2026)
        candidates (possible-corners points point-distances)
        width (int (math/sqrt (count input)))
        square (find-square candidates width)]
    (find-target-coordinates square (point-distances target))))

(defn solve [part]
  (io/report day (part-1 part) (part-2 part)))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (->> (parse-input :part-1)
       (filter #(= 2 (count (peek %))))
       (map first))

  (parse-input :test)
  (b/time+ (part-1 :part-1))
  (b/time+ (part-1 :test))
  (b/time+ (part-2 :part-1))

  (part-2 :part-1)
  (part-2 :test)

  (part-2 :test)
  (b/time+ (part-1 :part-1)))
