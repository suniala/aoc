(ns aoc-2025.day7b
  (:require [clojure.string :as string]))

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
  (let [rendered (reduce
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
                   graph)]
    rendered))

(defn count-paths-for-ray [rendered row col debug-at-row]
  (if (= debug-at-row row) (println row col))
  (let [line (get rendered row)
        next-line (get rendered (inc row))
        ]
    (if (nil? next-line)
      ; reached the exit point
      1
      ; need to go further
      (case (get line col)
        \| (count-paths-for-ray rendered (inc row) col debug-at-row)
        \^ (+ (count-paths-for-ray rendered (inc row) (dec col) debug-at-row)
              (count-paths-for-ray rendered (inc row) (inc col) debug-at-row)
              )))))

(defn count-paths [rendered]
  (let [start-col (.indexOf (get rendered 0) \S)]
    (count-paths-for-ray rendered 1 start-col 20)))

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

(defn -main [] (let [solution (time (do-it "resources/day7-limited.txt"))]
                 ;(doseq [i (solution :a)] (println i))
                 ;(doseq [i (solution :b)] (println (string/join "" i)))
                 (println "count: " (solution :c))
                 ))
