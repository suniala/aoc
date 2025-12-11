(ns aoc-2025.day3a
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn find-max-joltage [bank]
  (let [
        joltage-strs (string/split bank #"")
        joltages (map-indexed (fn [idx joltage] {:idx idx :joltage (parse-long joltage)}) joltage-strs)
        first-idx (reduce
                    (fn [max next] (if (< (max :joltage) (next :joltage)) next max))
                    (drop-last joltages))
        second-idx (reduce
                     (fn [max next] (if (< (max :joltage) (next :joltage)) next max))
                     (drop (+ (first-idx :idx) 1) joltages))
        ]
    [first-idx second-idx]))

(defn do-it [path]
  (let [input (read-input path)
        max-joltages (map find-max-joltage input)]
    {:input input :maxs max-joltages}))

(defn -main [] (println (do-it "resources/day3-sample.txt")))
