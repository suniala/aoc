(ns aoc-2025.day3b
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn find-max-battery [joltage-idxs prev position target-size]
  (let [prev-idx (if (nil? prev) -1 (prev :idx))
        window (vec (drop (+ 1 prev-idx)
                          (drop-last (- target-size 1 position) joltage-idxs)))
        choices (vec (reverse
                       (sort-by
                         (fn [ji] [(ji :joltage) (- 0 (ji :idx))])
                         window)))
        max (first choices)
        ]
    max))

(defn get-idxs [bank]
  (let [joltage-strs (string/split bank #"")
        joltage-idxs (map-indexed (fn [idx joltage] {:idx idx :joltage joltage}) joltage-strs)]
    (vec joltage-idxs)))

(defn find-max-joltage [bank target-size]
  (let [joltage-idxs (get-idxs bank)
        max-batteries (reduce
                        (fn [acc position]
                          (let [prev (last acc)
                                next (find-max-battery joltage-idxs prev position target-size)]
                            (concat acc [next])))
                        [] (range 0 target-size))
        max-joltages (vec (map #(% :joltage) max-batteries))
        joltage (parse-long (string/join max-joltages))
        ]
    joltage))

(defn do-it [path]
  (let [input (read-input path)
        max-joltages (map (fn [bank] (find-max-joltage bank 12)) input)
        sum (reduce #(+ %1 %2) max-joltages)
        ]
    {:maxs max-joltages :sum sum}))

(defn -main [] (println (do-it "resources/day3-sample.txt")))
