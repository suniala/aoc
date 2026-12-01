(ns aoc-2025.day1a
  (:require [clojure.string :as string]))

(defn parse-instruction [item] (let [left (string/starts-with? item "L")
                                     sign (if left - +)
                                     count (parse-long (subs item 1))]
                                 (sign 0 count)))

(defn get-position [acc step]
  (let [prev (if (empty? acc) 50 (last acc))
        next-raw (+ prev step)
        next (mod next-raw 100)]
    (concat acc [next])))

(defn do-it [instructions]
  (let [steps (map parse-instruction instructions)
        positions (reduce get-position [] steps)
        zeroes (count (filter #(= 0 %) positions))]
    {:steps     steps
     :positions positions
     :zeroes    zeroes}))

(defn read-input [path] (string/split-lines (slurp path)))

(defn -main [] (println ((do-it (read-input "resources/day1.txt")) :zeroes)))