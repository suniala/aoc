(ns aoc-2025.day4a
  (:require [clojure.string :as string]))

(defn read-input [path] (string/split-lines (slurp path)))

(defn get-search-range [grid, row, col]
  (let [row-count (count grid)
        col-count (count (first grid))
        min-row (if (< row 1) row (- row 1))
        max-row (if (< row (- row-count 1)) (+ row 1) row)
        min-col (if (< col 1) col (- col 1))
        max-col (if (< col (- col-count 1)) (+ col 1) col)
        search-range (for [cell-row (range min-row (+ max-row 1))
                           cell-col (range min-col (+ max-col 1))
                           :let [coord {:row cell-row :col cell-col}]
                           :when (not (and (= row (coord :row)) (= col (coord :col))))]
                       coord)]
    (vec search-range)))

(defn is-accessible? [grid, row, col]
  (let [search-range (get-search-range grid row col)
        taken-cells (vec (filter (fn [coord]
                                   (let [cell-row (coord :row)
                                         cell-col (coord :col)
                                         row (get grid cell-row)
                                         cell (get row cell-col)]
                                     (= cell "@")))
                                 search-range))
        taken-count (count taken-cells)
        is (< taken-count 4)]
    is))

(defn get-barrel-access [grid]
  (map-indexed
    (fn [row cells]
      (map-indexed
        (fn [col symbol]
          (if (= symbol "@")
            (if (is-accessible? grid row col)
              "x"
              "@")
            "."))
        cells))
    grid))

(defn do-it [path]
  (let [input (read-input path)
        grid (vec (map (fn [line] (string/split line #"")) input))
        barrel-access (get-barrel-access grid)
        accessible-count (count (filter
                                  (fn [cell] (= cell "x"))
                                  (flatten barrel-access)))
        ]
    {:grid grid :accessible-barrels barrel-access :accessible-count accessible-count}))

(defn -main [] (let [solution (do-it "resources/day4-sample.txt")]
                 (println solution)))
