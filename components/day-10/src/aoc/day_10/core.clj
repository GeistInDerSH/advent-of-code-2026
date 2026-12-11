(ns aoc.day-10.core
  (:require [aoc.io.interface :as io]
            [clojure.data.priority-map :as pm]
            [clojure.string :as str]))

(def ^:const day 10)
(def ^:const ^:private directions
  [[-1 0]
   [1  0]
   [0  1]
   [0 -1]])

(defn- parse-board [raw]
  (->> (str/split-lines raw)
       (map-indexed vector)
       (mapcat (fn [[row line]]
                 (map-indexed (fn [col ch]
                                [[row col] ch])
                              line)))
       (into {})))

(defn parse-input [part]
  (let [input  (io/read-input-file day part)
        boards (str/split input #"\n\n")]
    (mapv parse-board boards)))

(defn- sub-boards [board]
  (let [max-cols (->> board keys (map peek)  (apply max) inc)
        max-rows (->> board keys (map first) (apply max) inc)]
    (loop [start  0
           col    1
           boards #{}]
      (if (< col max-cols)
        (if (every? #(= \# (board %))
                    (map vector (range max-rows) (repeat col)))
          (let [mini-board (->> board
                                (filter (fn [[[_ c] _]]
                                          (<= start c col)))
                                (into {}))]
            (recur col (inc col) (conj boards mini-board)))
          (recur start (inc col) boards))
        boards))))

(defn- find-symbol-pos [board sym]
  (->> board
       (filter #(= sym (peek %)))
       ffirst))

(defn- robots [board]
  (find-symbol-pos board \@))

(defn- shelters [board]
  (find-symbol-pos board \S))

(defn- move [[dr dc] [row col]]
  [(+ row dr) (+ col dc)])

(defn- passable? [board point]
  (and (board point)
       (not= \# (board point))))

(defn- distances [board]
  (let [start (shelters board)]
    (loop [queue [{:pos start, :length 0}]
           seen  #{}
           dist  {}]
      (if-let [{:keys [pos length]} (first queue)]
        (if (seen pos)
          (recur (next queue) seen dist)
          (let [length' (inc length)
                queue'  (->> directions
                             (map #(move % pos))
                             (filter #(passable? board %))
                             (map (fn [point] {:pos point, :length length'}))
                             (apply conj queue))]
            (recur queue'
                   (conj seen pos)
                   (assoc dist pos length))))
        dist))))

(defn part-1 [data]
  (->> data
       (map (fn [board]
              (let [boards (sub-boards board)
                    dists  (apply merge (map distances boards))
                    starts (mapv robots boards)]
                (reduce +
                        (map dists starts)))))
       (reduce *)))

(defn- updated-points-in-board [board points]
  (->> directions
       (mapv (fn [direction]
               (mapv (fn [point]
                       (let [point' (move direction point)]
                         (if (passable? board point')
                           point'
                           point)))
                     points)))))

(defn- a* [start neighbours-fn goal-fn heuristic-fn]
  (loop [queue    (pm/priority-map [start 0] 0)
         distance {start 0}
         visited  #{}]
    (if-let [[[node cost] _] (peek queue)]
      (let [queue (pop queue)]
        (cond
          (visited [node cost]) (recur queue distance visited)
          (goal-fn node) {:start    start
                          :goal     node
                          :distance distance}
          :else
          (let [visited (conj visited [node cost])

                [queue distance]
                (reduce
                 (fn [[queue distance] [node' next-cost]]
                   (let [cost' (+ cost next-cost)]
                     (if (> cost' (get distance node' Integer/MAX_VALUE))
                       [queue distance]
                       (let [heuristic-value (heuristic-fn node)]
                         (assert (nat-int? heuristic-value))
                         [(assoc queue
                                 [node' cost']
                                 (+ cost' heuristic-value))
                          (assoc distance node' cost')]))))
                 [queue distance]
                 (neighbours-fn node))]
            (recur queue distance visited))))
      {})))

(defn- neighbors-fn [board]
  (fn [state]
    (mapv vector
          (updated-points-in-board board state)
          (repeat 1))))

(defn- goal-fn [end]
  (fn [state]
    (every? (fn [[a b]] (= a b))
            (zipmap end state))))

(defn- heuristic-fn [boards]
  (let [dists (apply merge (map distances boards))]
    (fn [state]
      (->> state (map dists) (apply max)))))

(defn- broadcast-solve [board]
  (let [boards (sub-boards board)
        start  (mapv robots boards)
        end    (map shelters boards)
        result (a* start
                   (neighbors-fn board)
                   (goal-fn end)
                   (heuristic-fn boards))]
    (get-in result [:distance end])))

(defn part-2 [data]
  (->> data
       (map broadcast-solve)
       (reduce *)))

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (def test-input (parse-input :test))
  (def input (parse-input :part-1))
  (part-1 test-input)
  (part-1 input)
  (part-2 test-input)
  (part-2 input))
