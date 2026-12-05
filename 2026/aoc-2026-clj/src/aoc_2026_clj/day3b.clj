(ns aoc-2026-clj.day3b
  (:require [clojure.string :as string]))

(defn get-tree [tree-grid coord]
  (if (>= (:y coord) (count tree-grid))
    nil
    (first (filter (fn [tree] (= (:x tree) (:x coord)))
                   (nth tree-grid (:y coord))))
    )
  )

(defn do-it [raw-grid]
  (let [tree-grid (map-indexed (fn [y row]
                                 (filter #(= \# (:c %))
                                         (map-indexed (fn [x cell]
                                                        {:c cell :x x :y y})
                                                      row)))
                               raw-grid)
        square-candidates (flatten
                            (map (fn [row]
                                   (map (fn [tree]
                                          (map (fn [tree-after]
                                                 (let [d {:dx (- (:x tree-after) (:x tree))
                                                          :dy (- (:y tree-after) (:y tree))}
                                                       x0y1 {:x (- (:x tree) (:dy d))
                                                             :y (+ (:y tree) (:dx d))}
                                                       x1y1 {:x (+ (:x x0y1) (:dx d))
                                                             :y (+ (:y x0y1) (:dy d))}]
                                                   {:x0y0 tree
                                                    :x1y0 tree-after
                                                    :x0y1 x0y1
                                                    :x1y1 x1y1
                                                    }))
                                               (filter (fn [t]
                                                         (and (> (:x t) (:x tree))
                                                              (>= (:y t) (:y tree))))
                                                       (flatten tree-grid))))
                                        row))
                                 (drop-last 1 tree-grid)
                                 ))
        squares (filter (fn [candidate]
                          (let [x0y1 (get-tree tree-grid (:x0y1 candidate))
                                x1y1 (get-tree tree-grid (:x1y1 candidate))]
                            (and (not (nil? x0y1)) (not (nil? x1y1)))))
                        square-candidates)]
    {:result (count squares)}))

(defn read-input [path] (string/split-lines (slurp path)))

; 1794
(defn -main [] (println ((do-it (read-input "resources/day3.txt")) :result)))
