(ns aoc-2025.day2b
  (:require [clojure.string :as string]))

(defn parse-ranges [range-strs]
  (let [str-pairs (map #(string/split % #"-") range-strs)
        long-pairs (map #(map parse-long %) str-pairs)]
    long-pairs))

(defn get-sequences [ranges]
  (map #(range (first %) (+ (last %) 1)) ranges))

(defn has-repeating-part? [id size part-size]
  (assert (= 0 (mod size part-size)))
  (let [first-part (subs id 0 part-size)
        first-non-matching-start (first
                                   (filter
                                     (fn [start] (not (= first-part (subs id start (+ start part-size)))))
                                     (range part-size size part-size)))
        all-matching (nil? first-non-matching-start)]
    all-matching))

(defn test-foobar [id]
  (let [size (+ (long (Math/log10 id)) 1)
        part-max-size (long (/ size 2))
        foobar-statuses (map
                          #(has-repeating-part? (str id) size %)
                          (filter #(= 0 (mod size %)) (range 1 (+ part-max-size 1))))
        foobars (filter #(= true %) foobar-statuses)]
    (or (first foobars) false)))

(defn find-foobars [id-sec]
  (let [foobarred (map (fn [id] {:id id :foobar (test-foobar id)}) id-sec)
        foobars (filter #(% :foobar) foobarred)]
    (map #(% :id) foobars)))

(defn read-input [path] (slurp path))

(defn do-it [path]
  (let [input (read-input path)
        ranges (parse-ranges (string/split input #","))
        sequences (get-sequences ranges)
        foobars (flatten (map find-foobars sequences))
        total (apply + foobars)]
    {:foobars foobars :total total}))

(defn -main [] (println (do-it "resources/day2.txt")))