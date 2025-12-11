(ns aoc-2025.day3a
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn find-max-joltage [bank]
  (let [
        joltage-strs (string/split bank #"")
        [max-0 max-1] (take 2 (reverse (sort joltage-strs)))
        max-0-idx (.indexOf joltage-strs max-0)
        ; Find from right to left
        max-1-idx (first (filter #(= max-1 (get joltage-strs %)) (reverse (filter #(not (= % max-0-idx)) (range 0 (count joltage-strs))))))
        joltage (if (< max-0-idx max-1-idx) (parse-long (str max-0 max-1)) (parse-long (str max-1 max-0)))
        ]
    joltage))

(defn do-it [path]
  (let [input (read-input path)
        max-joltages (map find-max-joltage input)
        sum (reduce #(+ %1 %2) max-joltages)]
    {:maxs max-joltages :sum sum}))

(defn -main [] (println (do-it "resources/day3-sample.txt")))
