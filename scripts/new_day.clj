(ns new-day
  "Creates a new Advent of Code day component, replicating the structure of day-01.

  Usage:
    clojure -M:new-day <day-number>

  Example:
    clojure -M:new-day 2  ->  creates components/day-02"
  (:require [clojure.java.io :as io]))

;; ---------------------------------------------------------------------------
; Helpers
;; ---------------------------------------------------------------------------

(defn- padded-day [n]
  (format "%02d" n))

(defn- component-dir [day-str]
  (str "components/day-" day-str))

(defn- day-ns-name [day-str]
  (str "day-" day-str))

(defn- day-ns-dir [day-str]
  (str "day_" day-str)) ;; Clojure convention: hyphens → underscores in paths

;; ---------------------------------------------------------------------------
; File templates
;; ---------------------------------------------------------------------------

(defn- deps-edn []
  "{:paths [\"src\" \"resources\"]
 :deps {}
 :aliases {:test {:extra-paths [\"test\"]
                  :extra-deps {}}}}
")

(defn- core-clj [ns-name day-num]
  (str "(ns aoc." ns-name ".core\n"
       "  (:require [aoc.io.interface :as io]))\n\n"
       "(def ^:const day " day-num ")\n\n"
       "(defn parse-input [part]\n"
       "  (io/read-input-file day part))\n\n"
       "(defn part-1 [data])\n\n"
       "(defn part-2 [data])\n\n"
       "(defn solve [part]\n"
       "  (let [data (parse-input part)]\n"
       "    (io/report day (part-1 data) (part-2 data))))\n"))

(defn- interface-clj [ns-name]
  (str "(ns aoc." ns-name ".interface\n"
       "  (:require [aoc." ns-name ".core :as core]))\n\n"
       "(defn parse-input [part]\n"
       "  (core/parse-input part))\n\n"
       "(defn part-1 [data]\n"
       "  (core/part-1 data))\n\n"
       "(defn part-2 [data]\n"
       "  (core/part-2 data))\n\n"
       "(defn solve [part]\n"
       "  (core/solve part))\n\n"
       "(comment\n"
       "  (solve :test))\n"))

(defn- interface-test-clj [ns-name]
  (str "(ns aoc." ns-name ".interface-test\n"
       "  (:require [aoc." ns-name ".interface :as " ns-name "]\n"
       "            [clojure.test :as test :refer [deftest are]]))\n\n"
       "(deftest part-1-test\n"
       "  (are [part answer] (= (" ns-name "/part-1 (" ns-name "/parse-input part))\n"
       "                        answer)\n"
       "    :test   nil\n"
       "    :part-1 nil))\n\n"
       "(deftest part-2-test\n"
       "  (are [part answer] (= (" ns-name "/part-2 (" ns-name "/parse-input part))\n"
       "                        answer)\n"
       "    :test   nil\n"
       "    :part-1 nil))\n"))

(defn- empty-content []
  "")

;; ---------------------------------------------------------------------------
; Directory & file creation
;; ---------------------------------------------------------------------------

(defn- ensure-dir [path]
  (when-not (.exists (io/file path))
    (.mkdirs (io/file path))))

(defn- write-file [path content]
  (ensure-dir (str (io/file path) "/.."))
  (spit path content)
  (println "  Created" path))

(defn- create-component [day-num day-str]
  (let [base    (component-dir day-str)
        ns      (day-ns-name day-str)
        ns-dir  (day-ns-dir day-str)]
    (println "Creating" base "...")

    ;; src
    (write-file (str base "/src/aoc/" ns-dir "/core.clj")
                (core-clj ns day-num))
    (write-file (str base "/src/aoc/" ns-dir "/interface.clj")
                (interface-clj ns))

    ;; test
    (write-file (str base "/test/aoc/" ns-dir "/interface_test.clj")
                (interface-test-clj ns))

    ;; resources
    (write-file (str base "/resources/" ns "/part_1.txt") (empty-content))
    (write-file (str base "/resources/" ns "/part_2.txt") (empty-content))
    (write-file (str base "/resources/" ns "/test_data.txt") (empty-content))

    ;; component deps.edn
    (write-file (str base "/deps.edn") (deps-edn))

    base))

;; ---------------------------------------------------------------------------
; Main
;; ---------------------------------------------------------------------------

(defn -main [& args]
  (if (empty? args)
    (do
      (println "Usage: clojure -M:new-day <day-number>")
      (println "Example: clojure -M:new-day 2")
      (System/exit 1))
    (let [day-num (parse-long (first args))
          day-str (padded-day day-num)
          base    (create-component day-num day-str)]
      (println "\nDone! Component" base "is ready.")
      (println "Be sure to add it to your root deps.edn"))))
