(ns aoc-2025.day8b
  (:require [clojure.set :as sets]
            [clojure.string :as string])
  (:import (java.util.concurrent.atomic AtomicInteger)))

(defn read-input [path] (vec (string/split-lines (slurp path))))

(defn calc-distance [a b]
  (let [
        dx (- (get a 0) (get b 0))
        dy (- (get a 1) (get b 1))
        dz (- (get a 2) (get b 2))
        dist (Math/hypot dz (Math/hypot dx dy))
        ]
    dist))

(defn calculate-reduce-transient-vec [points]
  (persistent!
    (:distance-pairs
      (reduce
        (fn [acc a]
          (loop [distance-pairs (:distance-pairs acc)
                 rem-points (:rem-points acc)]
            (if (empty? rem-points)
              ; finish
              {:distance-pairs distance-pairs
               :rem-points     (drop 1 (:rem-points acc))}
              ; continue
              (let [b (first rem-points)]
                (recur
                  (conj! distance-pairs {
                                         :a        (:point a)
                                         :b        (:point b)
                                         :distance (calc-distance (:coord a) (:coord b))
                                         })
                  (drop 1 rem-points)))
              ))
          )
        {:distance-pairs (transient []) :rem-points (drop 1 points)}
        points))))

(defn collect-circuit [connected-boxes collected-hashset current-box]
  (let [connections (connected-boxes current-box)
        new-connections (vec (filter #(not (.contains collected-hashset %)) connections))
        ]
    (.addAll collected-hashset new-connections)
    (doseq [i new-connections] (collect-circuit connected-boxes collected-hashset i))))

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
        points (time (vec (map (fn [p] {:point p :coord (vec (map parse-long (string/split p #",")))}) boxes)))
        pair-distances (time (calculate-reduce-transient-vec points))
        by-distance (time (vec (sort-by :distance pair-distances)))
        step-that-combines-all-circuits (time (first (filter #(= 1 (count (% :circuits))) (circuit-forming-iteration boxes by-distance))))
        last-pair [(:a (step-that-combines-all-circuits :prev-pair)) (:b (step-that-combines-all-circuits :prev-pair))]
        xs (map #(parse-long (first (string/split % #","))) last-pair)
        checksum (reduce * xs)
        ]
    {
     :step-that-combines-all-circuits step-that-combines-all-circuits
     :checksum                        checksum
     }))

; powerprofilesctl set performance
;"Elapsed time: 14.093463 msecs"
;"Elapsed time: 299.111938 msecs"
;"Elapsed time: 595.593904 msecs"
;"Elapsed time: 267.54167 msecs"
;"Elapsed time: 1187.639278 msecs"
; 7893123992
(defn -main [] (let [solution (time (do-it "resources/day8.txt"))]
                 ;(doseq [i solution] (println i))
                 (println (:checksum solution))
                 ))
