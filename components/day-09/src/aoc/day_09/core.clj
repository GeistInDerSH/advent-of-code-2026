(ns aoc.day-09.core
  (:require [aoc.io.interface :as io]
            [clojure.string :as str])
  (:import
   (clojure.lang PersistentQueue)))

(def ^:const day 9)
(def ^:const ^:private shapes "|-F7LJ#")
(def ^:const ^:private dirs [[0 -1] [1 0] [0 1] [-1 0]])
(def ^:const ^:private cost [2 3 5 7 11 13])
(def ^:const ^:private wall (bit-shift-left 1 6))

(defn- shape-bit [c]
  (bit-shift-left 1 (str/index-of shapes c)))

(def ^:const ^:private connections
  (->> ["|LJ" "-FL" "|F7" "-7J"]
       (mapv (fn [s]
               (reduce bit-or 0 (map shape-bit s))))))

(defn- parse [lines]
  (mapv (fn [line]
          (mapv (fn [c]
                  (if (= c \.)
                    (dec wall)
                    (shape-bit c)))
                line))
        lines))

(defn- next-pos [[row col] d]
  (let [[d-row d-col] (dirs d)]
    [(+ row d-row) (+ col d-col)]))

(defn- at [board [row col]]
  (get-in board [col row] wall))

(defn- revise [board point]
  (reduce (fn [dom d]
            (let [n        (at board (next-pos point d))
                  back     (connections (mod (+ d 2) 4))
                  not-back (bit-not back)
                  or-bits (let [c  (connections d)
                                b0 (if (zero? (bit-and n back))
                                     0
                                     c)
                                b1 (if (zero? (bit-and n not-back))
                                     0
                                     (bit-not c))]
                            (bit-or b0 b1))]
              (bit-and dom or-bits)))
          (at board point)
          (range 4)))

(defn- fixpoint [f state]
  (loop [prev state]
    (let [curr (f prev)]
      (if (= prev curr)
        curr
        (recur curr)))))

(defn- known-piece? [p]
  (and (= 1 (Integer/bitCount p))
       (not= p wall)))

(defn- score [board]
  (reduce +
          (for [row (range (count board))
                col (range (count (first board)))
                :let [d (get-in board [row col])]]
            (if (known-piece? d)
              (* (long (cost (Integer/numberOfTrailingZeros d)))
                 (long (+ 1 row (* 1000 col))))
              0))))

(defn- propagate [board]
  (let [height (count board)
        width  (count (first board))
        points (for [y (range height)
                     x (range width)]
                 [x y])]
    (loop [grid  board
           queue (into PersistentQueue/EMPTY points)]
      (if (empty? queue)
        grid
        (let [[x y :as point] (peek queue)
              queue           (pop queue)
              old             (at grid point)
              new             (revise grid point)]
          (if (= old new)
            (recur grid queue)
            (let [grid (assoc-in grid [y x] new)
                  neighbors (for [d (range 4)
                                  :let [[nx ny] (next-pos point d)]
                                  :when (and (<= 0 nx (dec width))
                                             (<= 0 ny (dec height)))]
                              [nx ny])]
              (recur grid (into queue neighbors)))))))))

(defn parse-input [part]
  (->> (io/read-input-file-lines day part)
       parse
       propagate))

(defn part-1 [data]
  (score data))

(defn- forced [board point]
  (let [dom (at board point)]
    (filterv (fn [d]
               (= 0 (bit-and dom (bit-not (connections d)))))
             (range 4))))

(defn- is-end? [board point]
  (= 1
     (count (forced board point))))

(defn- other-end [board point]
  (loop [prev point
         cur  point]
    (let [nxt (->> (forced board cur)
                   (map #(next-pos cur %))
                   (remove #(= % prev))
                   first)]
      (if (is-end? board nxt)
        nxt
        (recur cur nxt)))))

(defn- prune [board]
  (mapv (fn [y row]
          (mapv (fn [x dom]
                  (let [point [x y]]
                    (if-not (is-end? board point)
                      dom
                      (let [end (other-end board point)
                            d   (->> (range 4)
                                     (filter #(= (next-pos point %) end))
                                     first)]
                        (if (some? d)
                          (bit-and dom (bit-not (connections d)))
                          dom)))))
                (range)
                row))
        (range)
        board))

(defn part-2 [data]
  (->> data
       (fixpoint (comp propagate prune))
       score))

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (def input (parse-input :part-1))

  (prof/serve-ui 8080)

  (prof/profile
   (part-2 input))

  (b/time+ ;; 915.66 us
   (part-1 input))
  (b/time+ ;; 148.80 ms
   (part-2 input))

  (solve :part-1))
