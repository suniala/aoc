(ns aoc-2025.day6a
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn get-op [op-str]
  (case op-str
    "+" +
    "-" -
    "*" *
    "/" /))

(defn do-it [path]
  (let [input (read-input path)
        line-items (vec (map
                          (fn [line] (vec (filter #(not (empty? %)) (string/split line #"\s+"))))
                          input))
        ; reverse and zip together (so that operation is first in each problem)
        problems (apply map vector (reverse line-items))
        solutions (vec (map
                         (fn [problem] (apply
                                         (get-op (first problem))
                                         (map
                                           parse-long
                                           (rest problem))))
                         problems))
        total (reduce + solutions)
        ]
    {
     :a input
     :b line-items
     :c problems
     :d solutions
     :e total
     }))

(defn -main [] (let [solution (do-it "resources/day6.txt")]
                 (println solution)))
