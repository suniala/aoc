(ns aoc-2026-clj.day2a)

(def pattern "roygbv")
(def pattern-len (count pattern))
(def indices (apply hash-map (flatten (map-indexed (fn [idx point] [point idx]) pattern))))

(defn distance [wp1 wp2]
  (let [from (get indices wp1)
        to (get indices wp2)
        ]
    (if (> to from)
      (- to from)
      (+ pattern-len (- to from))
      )))

(defn do-it [waypoints]
  (let [edges (map vector
                   ; add "r" because the robot always starts at "r"
                   (str "r" waypoints)
                   waypoints)
        distances (map #(apply distance %) edges)
        total (reduce + distances)]
    {:edges     edges
     :distances distances
     :result    total}))

(defn read-input [path] (slurp path))

; 3505
(defn -main [] (println ((do-it (read-input "resources/day2.txt")) :result)))
