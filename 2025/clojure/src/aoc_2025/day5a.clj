(ns aoc-2025.day5a
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn do-it [path]
  (let [input (read-input path)
        range-strs (take-while (fn [line] (not (empty? line))) input)
        id-strs (filter #(not (empty? %)) (drop-while (fn [line] (not (empty? line))) input))
        ranges (map #(map parse-long (string/split % #"-")) range-strs)
        ids (map parse-long id-strs)
        fresh-ids (vec (filter
                         (fn [id] (some
                                    (fn [range] (and (>= id (first range)) (<= id (last range))))
                                    ranges))
                         ids))
        ]
    {:a range-strs :b id-strs :c ranges :d fresh-ids :e (count fresh-ids)}))

(defn -main [] (let [solution (do-it "resources/day5.txt")]
                 (println solution)))
