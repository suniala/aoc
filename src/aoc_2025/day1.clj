(ns aoc-2025.day1
  (:require [clojure.string :as string]))

(defn parse-instruction [item] (let [left (string/starts-with? item "L")
                                     sign (if left - +)
                                     count (parse-long (subs item 1))]
                                 (sign 0 count)))

(defn get-position [acc step]
  (let [prev (if (empty? acc) 50 (last acc))
        next-raw (+ prev step)
        next (if (< next-raw 0)
               (+ 100 next-raw)
               (if (> next-raw 99)
                 (- next-raw 100)
                 next-raw))]
    (concat acc [next])))

(defn do-it [instructions]
  (let [steps (map parse-instruction instructions)
        positions (reduce get-position [] steps)
        zeroes (count (filter #(= 0 %) positions))]
    {:steps     steps
     :positions positions
     :zeroes    zeroes}))

(def input '("L68"
              "L30"
              "R48"
              "L5"
              "R60"
              "L55"
              "L1"
              "L99"
              "R14"
              "L82"))

(defn -main [] (println (do-it input)))