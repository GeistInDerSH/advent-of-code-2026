(ns aoc.day-12.core
  (:require [aoc.io.interface :as io]
            [clojure.math :as math]
            [clojure.string :as str])
  (:import
   (clojure.lang PersistentQueue)
   (java.util PriorityQueue Comparator)))

(def ^:const day 12)

(defn parse-grid [s]
  (let [rows (str/split-lines s)]
    {:width  (count (first rows))
     :height (count rows)
     :cells  (mapv vec rows)}))

(defn parse-input [part]
  (let [input (io/read-input-file day part)]
    (reduce (fn [[rec mun] block]
              (let [[first second third]
                    (take 3 (str/split block #"\n\n"))
                    key (nth first 6)]
                [(assoc rec key (parse-grid second))
                 (assoc mun key (parse-grid third))]))
            [{} {}]
            (str/split input #"\n\n\n"))))

(defn point-add [[row col] [dr dc]]
  [(+ row dr) (+ col dc)])

(def ^:const ^:private orthogonal
  [[0  -1]
   [-1  0]
   [0   1]
   [1   0]])

(defn grid-get [{:keys [cells]} [row col]]
  (nth (nth cells col) row))

(defn grid-contains? [{:keys [width height]} [row col]]
  (and (<= 0 row (dec width))
       (<= 0 col (dec height))))

(defn grid-points [{:keys [width height]}]
  (for [y (range height)
        x (range width)]
    [x y]))

(defn boundary-point? [[row col] end]
  (or (zero? row)
      (zero? col)
      (= row end)
      (= col end)))

(defn bfs [output grid start end]
  (loop [output output
         queue  (conj PersistentQueue/EMPTY [start 0])
         seen   #{start}]
    (if (empty? queue)
      output
      (let [[point cost] (peek queue)
            queue        (pop queue)]
        (if (and (not= point start)
                 (boundary-point? point end))
          (recur (update output start (fnil conj []) [point cost])
                 queue
                 seen)
          (let [cost' (inc cost)
                [queue seen]
                (reduce (fn [[queue seen] offset]
                          (let [next (point-add point offset)]
                            (if (and (grid-contains? grid next)
                                     (= \. (grid-get grid next))
                                     (not (contains? seen next)))
                              [(conj queue [next cost'])
                               (conj seen next)]
                              [queue seen])))
                        [queue seen]
                        orthogonal)]
            (recur output queue seen)))))))

(defn dijkstra [output graph start end]
  (let [queue (doto (PriorityQueue. 10
                                    (reify Comparator
                                      (compare [_ [_ a] [_ b]]
                                        (compare a b))))
                (.add [start 0]))]
    (loop [seen   {start 0}
           output output]
      (if-let [[point cost] (.poll queue)]
        (if (and (not= point start)
                 (boundary-point? point end))
          (recur seen
                 (update output start (fnil conj [])
                         [point cost]))
          (let [[seen output] (reduce (fn [[seen output] [point' dcost]]
                                        (let [next-cost (+ cost dcost)
                                              previous  (get seen point')]
                                          (if (or (nil? previous)
                                                  (< next-cost previous))
                                            (do
                                              (.add queue [point' next-cost])
                                              [(assoc seen point' next-cost)
                                               output])
                                            [seen output])))
                                      [seen output]
                                      (get graph point []))]
            (recur seen output)))
        output))))

(defn- mundane-edges [mundane room]
  (let [grid (get mundane room)
        size (:width grid)
        end  (dec size)
        mid  (quot size 2)
        starts [[mid 0]
                [0   mid]
                [mid end]
                [end mid]]]
    (reduce (fn [edges start]
              (bfs edges grid start end))
            {}
            starts)))

(declare dfs)
(defn- dfs-edges [size grid nested recursive mundane cost]
  (reduce (fn [edges point]
            (let [offset (mapv #(* % size) point)
                  room   (grid-get grid point)
                  inner  (dfs nested recursive mundane room cost)]
              (reduce-kv (fn [edges from destinations]
                           (let [from (point-add from offset)]
                             (update edges from (fnil into [])
                                     (map (fn [[to cost]]
                                            [(point-add to offset) cost])
                                          destinations))))
                         edges
                         inner)))
          {}
          (grid-points grid)))

(defn- recursive-edges [nested recursive mundane room depth]
  (let [grid   (get recursive room)
        size   (long (math/pow (:width grid) depth))
        cost   (dec depth)
        edges  (let [edges (dfs-edges size grid nested recursive mundane cost)
                     links (for [from (keys edges)
                                 offset orthogonal
                                 :let [to (point-add from offset)]
                                 :when (contains? edges to)]
                             [from to 1])]
                 (reduce (fn [edges [from to cost]]
                           (update edges from (fnil conj []) [to cost]))
                         edges
                         links))
        end    (dec (* (:width grid) size))
        starts (filter (fn [[row col]]
                         (or (zero? row)
                             (zero? col)
                             (= row end)
                             (= col end)))
                       (keys edges))]
    (reduce (fn [output start]
              (dijkstra output edges start end))
            {}
            starts)))

(defn dfs [nested recursive mundane room depth]
  (let [key [room depth]]
    (if-let [cached (get @nested key)]
      cached
      (let [edges (if (zero? depth)
                    (mundane-edges mundane room)
                    (recursive-edges nested recursive mundane room depth))]
        (swap! nested assoc key edges)
        edges))))

(defn part-1 [[recursive mundane]]
  (let [nested (atom {})
        last   (-> (get-in mundane [\T :width]) (math/pow 10) long dec)
        graph  (dfs nested recursive mundane \T 9)]
    (reduce-kv (fn [result start destinations]
                 (if (zero? (first start))
                   (reduce (fn [result [end cost]]
                             (if (= (first end) last)
                               (min result cost)
                               result))
                           result
                           destinations)
                   result))
               Long/MAX_VALUE
               graph)))

(defn part-2 [_]
  "Deliver the Supplies!")

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (def input (parse-input :part-1))

  (b/time+
   (part-1 input))

  (part-1 (parse-input :part-1))
  (part-1 (parse-input :test))

  (parse-input :test))
