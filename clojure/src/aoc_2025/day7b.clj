(ns aoc-2025.day7b
  (:require [clojure.string :as string])
  (:import (java.util HashMap)))

(defn read-input [path] (string/split-lines (slurp path)))

(defn render-char [char idx line prev-line]
  (let [prev (get line (dec idx))
        next (get line (inc idx))
        above (get prev-line idx)
        prev-above (get prev-line (dec idx))
        next-above (get prev-line (inc idx))
        ]
    (if (= \. char)
      (case above
        \S \|
        \| \|
        ; default
        (if (or
              (and (= \^ next) (= \| next-above))
              (and (= \^ prev) (= \| prev-above))
              )
          \|
          char)
        )
      char
      )))

(defn render [graph]
  (let [rendered (vec (reduce
                        (fn [acc line]
                          (vec (concat
                                 acc
                                 [(vec (map-indexed
                                         (fn [char-idx char]
                                           (render-char char char-idx line (last acc)))
                                         line))]
                                 ))
                          )
                        []
                        graph))]
    rendered))

(defn count-paths-for-ray [rendered lookup-map row col debug-at-row]
  (let [do-count (fn [row col]
               (count-paths-for-ray rendered lookup-map row col debug-at-row)
               )]
    (if (= debug-at-row row) (println row col))
    (let [line (get rendered row)
          next-line (get rendered (inc row))
          ]
      (if (nil? next-line)
        ; reached the exit point
        1
        ; need to go further
        (case (get line col)
          \| (do-count (inc row) col)
          \^ (let [key (str row "-" col)
                   known-path-count (.get lookup-map key)
                   path-count (if (nil? known-path-count)
                                (+
                                  (do-count (inc row) (dec col))
                                  (do-count (inc row) (inc col)))
                                known-path-count)
                   ]
               (if (nil? known-path-count)
                 (.put lookup-map key path-count))
               path-count))))))

(defn count-paths [rendered]
  (let [start-col (.indexOf (get rendered 0) \S)
        lookup-map (new HashMap)
        count (count-paths-for-ray rendered lookup-map 1 start-col 20)
        ]
    count))

(defn do-it [path]
  (let [input (read-input path)
        rendered (render input)
        count (count-paths rendered)
        ]
    {
     :a input
     :b rendered
     :c count
     }))

; 40941112789504
(defn -main [] (let [solution (time (do-it "resources/day7.txt"))]
                 ;(doseq [i (solution :a)] (println i))
                 ;(doseq [i (solution :b)] (println (string/join "" i)))
                 (println "count: " (solution :c))
                 ))
