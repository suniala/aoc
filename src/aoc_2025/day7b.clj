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

(defn assoc2 [trans-acc k v]
  (println "assoc! " k " " v)
  (assoc! trans-acc k v))

(defn count-paths-for-ray [rendered trans-acc row col debug-at-row]
  (if (= debug-at-row row) (println row col))
  (println row col)
  (let [line (get rendered row)
        next-line (get rendered (inc row))
        ]
    (if (nil? next-line)
      ; reached the exit point
      1
      ; need to go further
      (case (get line col)
        \| (count-paths-for-ray rendered trans-acc (inc row) col debug-at-row)
        \^ (let [key (str row "-" col)
                 known-path-count (trans-acc key)
                 path-count (if (nil? known-path-count)
                              (+
                                (count-paths-for-ray rendered trans-acc (inc row) (dec col) debug-at-row)
                                (count-paths-for-ray rendered trans-acc (inc row) (inc col) debug-at-row))
                              known-path-count)
                 ]
             (if (nil? known-path-count)
               (assoc2 trans-acc key path-count)
               nil)
             path-count)))))

(defn count-paths [rendered]
  (let [start-col (.indexOf (get rendered 0) \S)
        trans-acc (transient {})
        count (count-paths-for-ray rendered trans-acc 1 start-col 20)
        splitter-counts (persistent! trans-acc)
        ]
    [count splitter-counts]))

(defn do-it [path]
  (let [input (read-input path)
        rendered (render input)
        count (count-paths rendered)
        ]
    {
     :a input
     :b rendered
     :c (first count)
     :d (last count)
     }))

(defn -main [] (let [solution (time (do-it "resources/day7-sample.txt"))]
                 ;(doseq [i (solution :a)] (println i))
                 ;(doseq [i (solution :b)] (println (string/join "" i)))
                 (println "count: " (solution :c))
                 (println "count: " (solution :d))
                 ))
