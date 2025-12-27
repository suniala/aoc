(ns aoc-2025.day6b
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn get-op [op-str]
  (case op-str
    "+" +
    "*" *))

(defn solve-problem [group]
  (let [op-char (first (filter #(re-matches #"(\+|\*)" %) (flatten group)))
        number-chars (vec (map (fn [col] (filter #(re-matches #"\d+" %) col))
                               group))
        numbers (vec (map #(parse-long (string/join %))
                          number-chars))
        result (apply (get-op op-char) numbers)]
    result))

(defn do-it [path]
  (let [input (read-input path)
        char-lines (vec (map (fn [line] (string/split line #"")) input))
        ; zip chars from each line into columns
        columns (apply map vector char-lines)
        ; group by identifying the columns that contain only blanks
        grouped-columns (partition-by (fn [col-chars] (every? string/blank? col-chars)) columns)
        ; drop groups with only blanks
        problem-columns (vec (filter
                               (fn [x] (not-any? #(every? string/blank? %) x))
                               grouped-columns))
        results (vec (map solve-problem problem-columns))
        total (reduce + results)
        ]
    {
     :a input
     :b char-lines
     :c columns
     :d grouped-columns
     :e problem-columns
     :f results
     ; 6846480843636
     :g total
     }))

(defn -main [] (let [solution (do-it "resources/day6.txt")]
                 (println solution)))
