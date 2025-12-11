(ns aoc-2025.day3b
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn find-max-battery [joltage-idxs prev position target-size]
  (let [prev-idx (if (nil? prev) -1 (prev :idx))
        max (first
              (reverse
                (sort-by
                  #(% :joltage)
                  (drop (+ 1 prev-idx)
                        (drop-last (- target-size 1 position) joltage-idxs)))))
        ]
    max))

(defn find-max-joltage [bank]
  (let [
        joltage-strs (string/split bank #"")
        joltage-idxs (map-indexed (fn [idx joltage] {:idx idx :joltage joltage}) joltage-strs)
        max-l (find-max-battery joltage-idxs nil 0 2)
        max-r (find-max-battery joltage-idxs max-l 1 2)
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
