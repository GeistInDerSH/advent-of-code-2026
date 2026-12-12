(ns aoc.bench.runner
  (:require [criterium.core :as crit]))

(defn bench
  ([] (bench *ns*))
  ([name-space]
   (bench name-space {}))
  ([name-space {:keys [part-1? part-2? input-part]
                :or   {part-1?    true
                       part-2?    true
                       input-part :part-1}}]
   (let [ns-str     (str name-space)
         read-input (requiring-resolve (symbol ns-str "parse-input"))
         p1         (requiring-resolve (symbol ns-str "part-1"))
         p2         (requiring-resolve (symbol ns-str "part-2"))
         data (read-input input-part)]
     (when part-1?
       (println (format "Running %s/%s with input from %s"
                        ns-str 'part-1 input-part))
       (crit/quick-bench
        (p1 data)))
     (when part-2?
       (println (format "Running %s/%s with input from %s"
                        ns-str 'part-2 input-part))
       (crit/quick-bench
        (p2 data))))))
