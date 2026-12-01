(ns aoc-2025.day7a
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

(defn count-splits [rendered]
  (let [splits (vec (map-indexed
                     (fn [line-idx line]
                       (let [prev-line (get rendered (dec line-idx))]
                         (vec (map-indexed
                                #(and (= \^ %2) (= \| (get prev-line %1)))
                                line))))
                     rendered))]
    (count (filter identity (flatten splits)))))

(defn do-it [path]
  (let [input (read-input path)
        rendered (render input)
        count (count-splits rendered)
        ]
    {
     :a input
     :b rendered
     :c count
     }))

(defn -main [] (let [solution (do-it "resources/day7.txt")]
                 (doseq [i (solution :a)] (println i))
                 (doseq [i (solution :b)] (println (string/join "" i)))
                 (println "count: " (solution :c))
                 ))
