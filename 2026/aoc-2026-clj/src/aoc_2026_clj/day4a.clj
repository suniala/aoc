(ns aoc-2026-clj.day4a
  (:require [clojure.string :as string])
  (:import (java.util.regex Pattern)))

(defn rep-seq [rep items]
  (flatten (map (fn [i] (repeat rep i)) items)))

(defn make-combinations [colours places]
  (let [choices (count colours)
        place-seqs (map (fn [i]
                          (rep-seq (Math/pow choices i) (flatten (repeat colours))))
                        (range 0 places))
        ; zip sequences together with "map vector"
        combinations (apply map vector place-seqs)]
    combinations))

(defn make-patterns [start-places colours]
  ; flatten one level with "apply concat"
  (apply concat
         (map (fn [i]
                (let [choices (count colours)
                      places (+ start-places i)]
                  (take (Math/pow choices places) (make-combinations colours places))))
              (range))))

(defn pattern-match? [pattern barcode]
  (let [barcode-regex (Pattern/compile (str "^" (string/replace barcode "?" ".") ".*"))
        repeats (Math/ceil (double (/ (count barcode) (count pattern))))
        filled (apply str (repeat repeats pattern))]
    (not (nil? (re-matches barcode-regex filled)))))

(defn find-it [barcode]
  (let [non-wildcards (filter #(not= \? %) barcode)
        colours (if (empty? non-wildcards)
                  ["r"]
                  (vec (sort (set (map str non-wildcards)))))
        patterns (map #(apply str %) (make-patterns (count colours) colours))
        pattern (first (filter (fn [p]
                                 (pattern-match? p barcode)) patterns))]
    pattern))

(defn do-it [barcodes]
  (let [patterns (map find-it barcodes)
        counts (map count patterns)
        sum (reduce + counts)]
    {:result sum}))

(defn read-input [path] (string/split-lines (slurp path)))

; 7973
(defn -main [] (println ((time (do-it (read-input "resources/day4.txt"))) :result)))
