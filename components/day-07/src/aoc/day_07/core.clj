(ns aoc.day-07.core
  (:require [aoc.io.interface :as io]
            [clojure.string :as str]))

(def ^:const day 7)

(defn- parse-pairs [s]
  (map parse-long (re-seq #"-?\d+" s)))

(defn parse-input [part]
  (->> (io/read-input-file-lines day part)
       (mapv (fn [line]
               (let [parts (str/split line #" ")
                     k     (keyword (first parts))]
                 (case (nth parts 2)
                   "at" (let [[x y] (parse-pairs (peek parts))]
                          [k [:at x y]])
                   "between" (let [t1 (keyword (nth parts 3))
                                   t2 (keyword (nth parts 5))]
                               [k [:between t1 t2]])
                   (let [[x y] (parse-pairs (nth parts 2))]
                     [k [:from  x y (keyword (peek parts))]])))))))

(defn- resolve-positions [m k]
  (let [[act x y f] (m k)]
    (case act
      :at m
      :between (let [m' (-> m (resolve-positions x) (resolve-positions y))
                     [_ x-x x-y] (m' x)
                     [_ y-x y-y] (m' y)
                     x' (quot (+ x-x y-x) 2)
                     y' (quot (+ x-y y-y) 2)]
                 (assoc m' k [:at x' y']))
      :from (let [m' (resolve-positions m f)
                  [_ x' y'] (m' f)]
              (assoc m' k [:at (+ x x') (+ y y')])))))

(def ^:const ^:private target :SHOVEL)

(defn part-1 [data]
  (let [input   (into {} data)
        coll    (resolve-positions input target)
        [_ x y] (coll target)]
    (str x "," y)))

(defn- reduce-equation [row x y pivots]
  (loop [pivots' (:values pivots)
         row    row
         x      x
         y      y]
    (if-let [[pivot other ox oy] (first pivots')]
      (if-let [factor (pivot row)]
        (let [x' (- x (* factor ox))
              y' (- y (* factor oy))
              row' (reduce (fn [r [n c]]
                             (let [v (- (get r n 0)
                                        (* factor c))]
                               (if (zero? v)
                                 (dissoc r n)
                                 (assoc r n v))))
                           row
                           other)]
          (recur (next pivots') row' x' y'))
        (recur (next pivots') row x y))
      [row x y])))

(defn- add-equation [pivots row x y]
  (let [row (into {}
                  (filter #(not (zero? (peek %))))
                  row)
        [row x y] (reduce-equation row x y pivots)]
    (if (empty? row)
      (if (or x y)
        (throw (Exception. "Invalid equation"))
        pivots)
      (let [[pivot factor] (first row)
            row'   (into {}
                         (map (fn [[n c]]
                                [n (/ c factor)]))
                         row)
            idx (get-in pivots [:value-index pivot])
            value [pivot row' (/ x factor) (/ y factor)]]
        (if (nil? idx)
          (-> pivots
              (assoc-in [:value-index pivot] (count (:values pivots)))
              (update-in [:values] conj value))
          (assoc-in pivots [:values idx] value))))))

(defn- process [equations]
  (loop [equations equations
         pivots    {:value-index {}
                    :values      []}]
    (if-let [[k [instr x y t]] (first equations)]
      (let [[row x y] (case instr
                        :at [{k 1} x y]
                        :from [(update {k 1} t (fnil dec 0)) x y]
                        :between (-> {k 2}
                                     (update x (fnil dec 0))
                                     (update y (fnil dec 0))
                                     (vector 0 0)))]
        (recur (next equations)
               (add-equation pivots row x y)))
      pivots)))

(defn part-2 [data]
  (->> data
       process
       (reduce-equation {:X 1} 0 0)
       (drop 1)
       (map (partial * -1))
       (str/join ",")))

(defn solve [part]
  (let [data (parse-input part)]
    (io/report day (part-1 data) (part-2 data))))

(comment
  (require '[aoc.bench.interface :as b])
  (b/perf-tools)

  (def input (parse-input :part-1))

  (b/time+ ;; 40.65 us
   (part-1 input))

  (b/time+ ;; 5.39 ms
   (part-2 input)))
