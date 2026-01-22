(ns aoc-2025.day8b
  (:require [clojure.set :as sets]
            [clojure.string :as string])
  (:import (java.util HashMap)
           (java.util.concurrent.atomic AtomicInteger)))

(defn read-input [path] (vec (string/split-lines (slurp path))))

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

(defn collect-circuit [connected-boxes collected-hashset current-box]
  (let [connections (connected-boxes current-box)
        new-connections (vec (filter #(not (.contains collected-hashset %)) connections))
        ]
    (.addAll collected-hashset new-connections)
    (doseq [i new-connections] (collect-circuit connected-boxes collected-hashset i))))

(defn pairs-by-distance [pair-distances]
  (let [distance-and-pairs (vec (map
                                  (fn [p] {
                                           :a        (first (first p))
                                           :b        (last (first p))
                                           :distance (last p)
                                           })
                                  pair-distances))
        ; maybe it is enough to sort only by distance?
        by-distance (vec (sort-by :distance distance-and-pairs))
        ]
    by-distance))

(defn find-set-containing [item sets-map]
  (first (map
           (fn [e] [(key e) (val e)])
           (filter
             #(contains? (val %) item)
             sets-map))))


(defn circuit-forming-iteration
  "Returns an iteration that yields steps of combining circuits. Each item is a map with:
  :circuits - a map of current state of circuits
  :index - the index of next pair in boxes to connect
  :prev-pair - the pair that was previously connected"
  [boxes by-distance]
  (let [id-gen (new AtomicInteger)
        init-circuits (into {} (map (fn [box] [(.getAndIncrement id-gen) #{box}]) boxes))
        init-k {:circuits  init-circuits
                :index     0
                :prev-pair nil}
        next (fn [k]
               (let [circuits (k :circuits)
                     pair (get by-distance (k :index))
                     [circuit-a-key circuit-a] (find-set-containing (pair :a) circuits)
                     [circuit-b-key circuit-b] (find-set-containing (pair :b) circuits)
                     new-circuit (if (= circuit-a-key circuit-b-key)
                                   nil
                                   (sets/union circuit-a circuit-b))
                     new-circuits (if (nil? new-circuit)
                                    ; no change
                                    circuits
                                    ; remove old circuits and add new
                                    (assoc
                                      (apply dissoc circuits [circuit-a-key circuit-b-key])
                                      (.getAndIncrement id-gen) new-circuit)
                                    )
                     new-index (inc (k :index))
                     ]
                 {:circuits  new-circuits
                  :index     new-index
                  :prev-pair pair}))]
    (iteration next :initk init-k, :vf identity, :kf identity)))

(defn do-it [path]
  (let [boxes (read-input path)
        points (time (vec (map #(vec (map parse-long (string/split % #","))) boxes)))
        pair-distances (time (calculate-distances points))
        by-distance (time (pairs-by-distance pair-distances))
        step-that-combines-all-circuits (time (first (filter #(= 1 (count (% :circuits))) (circuit-forming-iteration boxes by-distance))))
        last-pair [(:a (step-that-combines-all-circuits :prev-pair)) (:b (step-that-combines-all-circuits :prev-pair))]
        xs (map #(parse-long (first (string/split % #","))) last-pair)
        checksum (reduce * xs)
        ]
    {
     ;:points           points
     ;:pair-distances pair-distances
     ;:closest-pairs closest-pairs
     ;:connected-boxes connected-boxes
     ;:circuits         circuits
     :step-that-combines-all-circuits step-that-combines-all-circuits
     :checksum                        checksum
     }))

;"Elapsed time: 13.689993 msecs"
;"Elapsed time: 4326.900526 msecs"
;"Elapsed time: 1652.97436 msecs"
;"Elapsed time: 196.37783 msecs"
;"Elapsed time: 6201.370413 msecs"
; 7893123992
(defn -main [] (let [solution (time (do-it "resources/day8.txt"))]
                 ;(doseq [i solution] (println i))
                 (println (:checksum solution))
                 ))
