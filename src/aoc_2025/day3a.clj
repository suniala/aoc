(ns aoc-2025.day3a
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn find-max-joltage [bank]
  (let [
        joltage-strs (string/split bank #"")
        joltage-idxs (map-indexed (fn [idx joltage] {:idx idx :joltage joltage}) joltage-strs)
        max-l (first (reverse (sort-by #(% :joltage) (drop-last 1 joltage-idxs))))
        max-r (first (reverse (sort-by #(% :joltage) (drop (+ 1 (max-l :idx)) joltage-idxs))))
        joltage (parse-long (str (max-l :joltage) (max-r :joltage)))
        ]
    joltage))

(defn do-it [path]
  (let [input (read-input path)
        max-joltages (map find-max-joltage input)
        sum (reduce #(+ %1 %2) max-joltages)
        ]
    {:maxs max-joltages :sum sum}))

(defn -main [] (println (do-it "resources/day3-sample.txt")))
