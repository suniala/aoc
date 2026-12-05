(ns aoc-2026-clj.day3a
  (:require [clojure.string :as string]))

(defn do-it [raw-grid]
  (let [tree-grid (map-indexed (fn [y row]
                                 (filter #(= \# (:c %))
                                         (map-indexed (fn [x cell]
                                                        {:c cell :x x :y y})
                                                      row)))
                               raw-grid)
        top-candidates (flatten
                         (map (fn [row]
                                (map (fn [tree]
                                       (map (fn [tree-after]
                                              (assoc tree :len (- (:x tree-after) (:x tree))))
                                            (drop-while (fn [other]
                                                          (<= (:x other) (:x tree)))
                                                        (nth tree-grid (:y tree)))))
                                     row))
                              (drop-last 1 tree-grid)))
        squares (filter (fn [x0y0]
                          (let [y1 (+ (:y x0y0) (:len x0y0))
                                ; nth throws if out-of-bounds, so check manually
                                y1-row (if (>= y1 (count tree-grid))
                                         nil
                                         (nth tree-grid y1))
                                x1 (+ (:x x0y0) (:len x0y0))
                                x0y1 (some (fn [other] (= (:x other) (:x x0y0))) y1-row)
                                x1y1 (some (fn [other] (= (:x other) x1)) y1-row)
                                ]
                            (and (not (nil? x0y1)) (not (nil? x1y1)))))
                        top-candidates)]
    {:result (count squares)}))

(defn read-input [path] (string/split-lines (slurp path)))

(defn -main [] (println ((do-it (read-input "resources/day3.txt")) :result)))
