(ns aoc-2026-clj.day1b
  (:require [clojure.string :as string]))

(defn do-it [ids]
  (let [freqs (frequencies ids)
        sorted (sort-by #(- 0 (val %)) freqs)
        top (take-last 3 sorted)
        gizmos (seq (map first top))
        checksum (reduce * (map parse-long gizmos))]
    {:sorted   sorted
     :top      top
     :checksum checksum
     }))

(defn read-input [path] (string/split-lines (slurp path)))

; 544753692
(defn -main [] (println ((do-it (read-input "resources/day1.txt")) :checksum)))
