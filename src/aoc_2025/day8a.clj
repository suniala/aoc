(ns aoc-2025.day8a
  (:require [clojure.string :as string])
  (:import (java.util HashMap)))

(defn read-input [path] (string/split-lines (slurp path)))

(defn get-key [a b] (sort [a b]))

(defn calc [a b]
  (let [
        dx (- (get a 0) (get b 0))
        dy (- (get a 1) (get b 1))
        dz (- (get a 2) (get b 1))
        lxy (Math/hypot dx dy)
        lxyz (Math/hypot lxy dz)
        ]
    lxyz))

(defn calc-distance [a b lookup-map]
  (let [key (get-key a b)
        existing-distance (.get lookup-map key)
        distance (if (nil? existing-distance)
                   (calc a b)
                   existing-distance)
        ]
    (if (nil? existing-distance) (.put lookup-map key distance))
    distance))

(defn do-cal [points]
  (let [lookup-map (new HashMap)
        ]
    (doseq [a points]
      (doseq [b (filter #(not (= a %)) points)]
        (calc-distance a b lookup-map))
      )
    lookup-map))

(defn do-it [path]
  (let [input (read-input path)
        points (vec (map #(vec (map parse-long (string/split % #","))) input))
        distances (do-cal points)
        ]
    {
     :a points
     :b distances
     }))

(defn -main [] (let [solution (time (do-it "resources/day8.txt"))
                     distance-count (count (solution :b))]
                 (println distance-count)
                 ))
