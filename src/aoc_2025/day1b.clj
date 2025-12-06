(ns aoc-2025.day1b
  (:require [clojure.string :as string]))

(defn parse-instruction [item] (let [left (string/starts-with? item "L")
                                     sign (if left - +)
                                     count (parse-long (subs item 1))]
                                 (sign 0 count)))

(defn get-position [acc step]
  (let [prev (if (empty? acc) 50 ((last acc) :position))
        next-raw (+ prev step)
        zeroes-from-sign (if (or (and (< prev 0) (> next-raw 0))
                                 (and (> prev 0) (< next-raw 0)))
                           1 0)
        zeroes-from-multiples (long (/ (double (- (abs next-raw) 1)) 100))
        next (mod next-raw 100)]
    (concat acc [{:position next :transient-zeroes (+ zeroes-from-sign zeroes-from-multiples)}])))

(defn do-it [instructions]
  (let [steps (map parse-instruction instructions)
        positions (reduce get-position [] steps)
        zeroes-positions (count (filter #(= 0 (% :position)) positions))
        transient-zeroes (apply + (map :transient-zeroes positions))]
    {:steps     steps
     :positions positions
     :zeroes    (+ zeroes-positions transient-zeroes)}))

(defn read-input [path] (string/split-lines (slurp path)))

(defn -main [] (println ((do-it (read-input "resources/day1.txt")) :zeroes)))