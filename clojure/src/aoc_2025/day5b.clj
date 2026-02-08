(ns aoc-2025.day5b
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn combine-ranges [ranges]
  (let [all-positions (flatten (map
                                 (fn [range] [{:pos (first range) :start true} {:pos (last range) :start false}])
                                 ranges))
        sorted-positions (sort-by (fn [point] [(point :pos) (if (point :start) 0 1)]) all-positions)
        combined (reduce (fn [acc point]
                           (if (point :start)
                             ; start point
                             (if (nil? (acc :start-pos))
                               ; start new range
                               (merge acc {:start-pos (point :pos) :open 1})
                               ; continue existing range
                               (update acc :open inc))
                             ; end point
                             (if (= 1 (acc :open))
                               ; end range
                               {:start-pos nil
                                :open      0
                                :ranges    (conj (acc :ranges) [(acc :start-pos) (point :pos)])}
                               ; still continuing range
                               (update acc :open dec)
                               )))
                         {:start-pos nil :open 0 :ranges []}
                         sorted-positions)
        ]
    combined))

; 360341832208407
(defn do-it [path]
  (let [input (read-input path)
        range-strs (take-while (fn [line] (not (empty? line))) input)
        ranges (map #(map parse-long (string/split % #"-")) range-strs)
        comb-ranges (combine-ranges ranges)
        fresh-id-counts (map (fn [range] (+ 1 (- (last range) (first range)))) (comb-ranges :ranges))
        count (reduce + fresh-id-counts)
        ]
    {
     :a range-strs
     :b ranges
     :c comb-ranges
     :d fresh-id-counts
     :e count
     }))

(defn -main [] (let [solution (do-it "resources/day5.txt")]
                 (println solution)))
