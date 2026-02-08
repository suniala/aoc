(ns aoc-2025.day8a
  (:require [clojure.string :as string])
  (:import (java.util HashMap HashSet)))

(defn read-input [path] (string/split-lines (slurp path)))

(defn get-key [a b] (sort [a b]))

(defn calc-distance [a b]
  (let [
        dx (- (get a 0) (get b 0))
        dy (- (get a 1) (get b 1))
        dz (- (get a 2) (get b 2))
        dist (Math/hypot dz (Math/hypot dx dy))
        ]
    dist))

(defn calc-distance-or-lookup [a b lookup-map]
  (let [key (get-key a b)
        existing-distance (.get lookup-map key)
        distance (if (nil? existing-distance)
                   (calc-distance a b)
                   existing-distance)
        ]
    (if (nil? existing-distance) (.put lookup-map key distance))
    distance))

(defn coord-to-key [coord]
  (string/join "," coord))

(defn calculate-distances [points]
  (let [lookup-map (new HashMap)]
    (doseq [a points]
      (doseq [b (filter #(not (= a %)) points)]
        (calc-distance-or-lookup a b lookup-map))
      )
    ; convert to clojure map and convert coordinates to strings
    (update-keys
      (into {} lookup-map)
      (fn [coords] (map coord-to-key coords)))))

(defn update-connections-entry [connected-boxes key connection]
  (let [existing-connections (connected-boxes key)
        connections (if (nil? existing-connections) [] existing-connections)]
    {key (vec (concat connections [connection]))}))

(defn collect-circuit [connected-boxes collected-hashset current-box]
  (let [connections (connected-boxes current-box)
        new-connections (vec (filter #(not (.contains collected-hashset %)) connections))
        ]
    (.addAll collected-hashset new-connections)
    (doseq [i new-connections] (collect-circuit connected-boxes collected-hashset i))))

(defn get-circuit-boxes [connected-boxes start-box]
  (let [collected (new HashSet)]
    (.add collected start-box)
    (collect-circuit connected-boxes collected start-box)
    (into #{} collected)))

(defn collect-circuits [connected-boxes]
  (let [l (reduce
            (fn [acc box]
              (if (contains? (acc :rem-boxes) box)
                ; find boxes in circuit and drop them from list of remaining boxes
                (let [circuit-boxes (get-circuit-boxes connected-boxes box)
                      new-rem-boxes (apply disj (acc :rem-boxes) circuit-boxes)
                      new-circuits (vec (concat (acc :circuits) [circuit-boxes]))]
                  {:circuits new-circuits :rem-boxes new-rem-boxes})
                ; else no need to do anything
                acc))
            {:circuits [] :rem-boxes (into #{} (keys connected-boxes))}
            (keys connected-boxes))]
    (l :circuits)))

(defn get-closest-pairs [pair-distances limit]
  (let [distance-and-pairs (vec (map
                                  (fn [p] {
                                           :a        (first (first p))
                                           :b        (last (first p))
                                           :distance (last p)
                                           })
                                  pair-distances))
        ; maybe it is enough to sort only by distance?
        by-distance (vec (take limit (sort-by :distance distance-and-pairs)))
        ]
    by-distance))

(defn make-connections [closest-pairs]
  (let [connected-boxes (reduce (fn [acc item]
                                  (merge acc
                                         (update-connections-entry acc (:a item) (:b item))
                                         (update-connections-entry acc (:b item) (:a item))
                                         ))
                                {}
                                closest-pairs)
        ]
    connected-boxes))

(defn do-it [path limit]
  (let [input (read-input path)
        points (time (vec (map #(vec (map parse-long (string/split % #","))) input)))
        pair-distances (time (calculate-distances points))
        closest-pairs (time (get-closest-pairs pair-distances limit))
        connected-boxes (time (make-connections closest-pairs))
        circuits (time (collect-circuits connected-boxes))
        largest-circuits (time (vec (take 3 (sort-by #(- (count %)) circuits))))
        checksum (reduce * (map count largest-circuits))
        ]
    {
     ;:points           points
     ;:pair-distances pair-distances
     ;:closest-pairs closest-pairs
     ;:connected-boxes connected-boxes
     ;:circuits         circuits
     :largest-circuits largest-circuits
     :checksum         checksum
     }))

; 121770
(defn -main [] (let [solution (time (do-it "resources/day8.txt" 1000))]
                 (doseq [i solution] (println i))
                 ))
