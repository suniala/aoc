(ns aoc-2025.day2a
  (:require [clojure.string :as string]))

(defn parse-ranges [range-strs]
  (let [str-pairs (map #(string/split % #"-") range-strs)
        long-pairs (map #(map parse-long %) str-pairs)]
    long-pairs))

(defn even-length-id-is-foobar [id size]
  (assert (even? size) (str "size " size " must be even for " id))
  (let [left-normalizer (long (Math/pow 10 (long (/ size 2))))
        left (long (/ id left-normalizer))
        right (- id (* left left-normalizer))]
    (= left right)))

(defn test-foobar [id]
  (let [size (+ (long (Math/log10 id)) 1)
        even (even? size)]
    {:id id :foobar (if even (even-length-id-is-foobar id size) false)}))

(defn find-foobars [start-end]
  (let [[start end] start-end
        id-sec (range start (+ end 1))
        with-foobar (map test-foobar id-sec)
        foobars (filter #(% :foobar) with-foobar)]
    (map #(% :id) foobars)))

(defn read-input [path] (slurp path))

(defn do-it [path]
  (let [input (read-input path)
        ranges (parse-ranges (string/split input #","))
        foobars (flatten (map find-foobars ranges))
        total (apply + foobars)]
    {:foobars foobars :total total}))

(defn -main [] (println (do-it "resources/day2.txt")))