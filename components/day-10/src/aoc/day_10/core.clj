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
  (not= \# (board point \#)))

(defn- distances [board]
  (let [start (shelters board)]
    (loop [queue [{:pos start, :length 0}]
           seen  #{}
           dist  {}]
      (if-let [{:keys [pos length]} (first queue)]
        (if (seen pos)
          (recur (next queue) seen dist)
          (let [length' (inc length)
                queue'  (transduce (comp
                                    (map #(move % pos))
                                    (filter #(passable? board %))
                                    (map (fn [point]
                                           {:pos    point
                                            :length length'})))
                                   conj
                                   queue
                                   directions)]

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

(defn- a* [start neighbours-fn end heuristic-fn]
  (loop [queue    (pm/priority-map start (heuristic-fn start))
         distance {start 0}]
    (if-let [[node priority] (peek queue)]
      (let [queue (pop queue)
            cost  (- priority (heuristic-fn node))]
        (cond
          (not= cost (get distance node)) (recur queue distance)
          (= end node) {:start    start
                        :goal     node
                        :distance distance}

          :else (let [[queue distance]
                      (loop [neighbours (seq (neighbours-fn node))
                             queue      queue
                             distance   distance]
                        (if-let [node' (first neighbours)]
                          (let [cost' (inc cost)
                                limit (get distance node' Long/MAX_VALUE)]
                            (if (< cost' limit)
                              (let [priority' (+ cost' (heuristic-fn node'))]
                                (recur (next neighbours)
                                       (assoc queue node' priority')
                                       (assoc distance node' cost')))
                              (recur (next neighbours) queue distance)))
                          [queue distance]))]
                  (recur queue distance))))
      {})))

(defn- neighbors-fn [board]
  (fn [state]
    (->> directions
         (mapv (fn [direction]
                 (mapv (fn [point]
                         (let [point' (move direction point)]
                           (if (passable? board point')
                             point'
                             point)))
                       state))))))

(defn- heuristic-fn [boards]
  (let [dists (apply merge (map distances boards))]
    (fn [state]
      (transduce (map dists) max 0 state))))

(defn- broadcast-solve [board]
  (let [boards (sub-boards board)
        start  (mapv robots boards)
        end    (map shelters boards)
        result (a* start (neighbors-fn board) end (heuristic-fn boards))]
    (get-in result [:distance end])))

(defn part-2 [data]
  (transduce (map broadcast-solve) * data))

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (def test-input (parse-input :test))
  (def input (parse-input :part-1))

  (prof/serve-ui 8080)

  (prof/profile
   (part-2 input))

  (b/time+ ;; 5.12 ms
   (part-1 input))
  (b/time+ ;; 977.17 ms
   (part-2 input))

  (part-1 test-input)
  (part-1 input)
  (part-2 test-input)
  (part-2 input))
