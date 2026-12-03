(ns aoc-2026-clj.day2b)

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

(defn order-by-dist-desc [curr rem-set]
  (let [dists (map (fn [wp] [wp (distance curr wp)]) rem-set)
        sorted (sort-by #(- (second %)) dists)
        sorted-wps (seq (map first sorted))
        ]
    sorted-wps))

(defn find-next [wps-desc-dist waypoints]
  (let [counts (map (fn [wp]
                      {:wp    wp
                       :count (count (filter #(= wp %) waypoints))})
                    wps-desc-dist)
        first (first (filter #(> (:count %) 0) counts))]
    first))

(defn calcs [acc-dist curr rem-set waypoints]
  (let [wps-desc-dist (order-by-dist-desc curr rem-set)
        next (find-next wps-desc-dist waypoints)]
    (if (nil? next)
      acc-dist
      (let [dist-to-next (distance curr (:wp next))
            dist-between pattern-len
            next-dist (+ acc-dist dist-to-next (* dist-between (- (:count next) 1)))
            next-rem-set (disj rem-set (:wp next))]
        (calcs next-dist (:wp next) next-rem-set waypoints)))))

(defn do-it [waypoints]
  (let [rem-set (set pattern)
        dist (calcs 0 \r rem-set waypoints)]
    {
     :result dist}))

(defn read-input [path] (slurp path))

; 5869
(defn -main [] (println ((do-it (read-input "resources/day2.txt")) :result)))
