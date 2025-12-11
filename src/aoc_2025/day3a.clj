(ns aoc-2025.day3a
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn find-max-joltage [bank]
  (let [
        joltage-strs (string/split bank #"")
        max-l (first (reverse (sort (drop-last 1 joltage-strs))))
        max-l-idx (.indexOf joltage-strs max-l)
        max-r (first (reverse (sort (drop (+ 1 max-l-idx) joltage-strs))))
        joltage (parse-long (str max-l max-r))
        ]
    joltage))

(defn do-it [path]
  (let [input (read-input path)
        max-joltages (map find-max-joltage input)
        sum (reduce #(+ %1 %2) max-joltages)
        ]
    {:maxs max-joltages :sum sum}))

(defn -main [] (println (do-it "resources/day3.txt")))
