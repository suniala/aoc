(ns aoc-2026-clj.day4b
  (:require [clojure.string :as string]))

; matching pattern or nil
(defn try-pattern [length barcode]
  (let [indexed-barcode (map-indexed (fn [i c] [i c]) barcode)
        collectors (map (fn [pattern-i]
                          (map #(second %)                  ; drop index
                               (filter (fn [i-c] (let [i (first i-c)
                                                       target-i (- i pattern-i)
                                                       offset (mod target-i length)]
                                                   (= 0 offset)))
                                       indexed-barcode))
                          ) (range 0 length))
        results (map (fn [collector]
                       (reduce (fn [prev code]
                                 (cond
                                   (= prev code) code
                                   (= prev \?) code
                                   (= code \?) prev
                                   :else (reduced :conflict)))
                               \?
                               collector)
                       ) collectors)
        pattern (if (some #(= :conflict %) results)
                  nil
                  (apply str results))
        ]
    pattern))

(defn find-pattern [barcode]
  (let [trials (map (fn [length] (try-pattern length barcode)) (range 1 10000))]
    (first (filter #(not (nil? %)) trials))))

(defn do-it [split-barcodes]
  (let [barcode (apply str split-barcodes)
        pattern (find-pattern barcode)]
    {:result (count pattern)}))

(defn read-input [path] (string/split-lines (slurp path)))

; 1919
(defn -main [] (println ((time (do-it (read-input "resources/day4.txt"))) :result)))
