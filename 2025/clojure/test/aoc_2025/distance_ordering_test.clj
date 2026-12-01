(ns aoc-2025.distance_ordering_test
  (:require [clojure.string :as string]
            [clojure.test :refer :all])
  (:import (java.util ArrayList)
           (java.util.concurrent.atomic AtomicInteger)))

(defn read-input [path] (vec (string/split-lines (slurp path))))

(defn with-print [print? x]
  (if print? (println x))
  x)

(defn calc-distance [a b]
  (let [
        dx (- (get a 0) (get b 0))
        dy (- (get a 1) (get b 1))
        dz (- (get a 2) (get b 2))
        dist (Math/hypot dz (Math/hypot dx dy))
        ]
    dist))

(defn calc-distance-estimate [a b]
  (let [
        dx (abs (- (get a 0) (get b 0)))
        dy (abs (- (get a 1) (get b 1)))
        dz (abs (- (get a 2) (get b 2)))
        dist (+ dx dy dz)
        ]
    dist))

(defn calc-distance-dummy [a b] 1)

(defn calculate-reduce-vec [f points]
  (vec (:distance-pairs
         (reduce
           (fn [acc a]
             (let [distances (map (fn [b] [(f a b) [a b]]) (:rem-points acc))]
               {:distance-pairs (concat (:distance-pairs acc) distances) :rem-points (drop 1 (:rem-points acc))}
               ))
           {:distance-pairs [] :rem-points (drop 1 points)}
           points))))

(defn calculate-reduce-hashmap [f points]
  (:distance-pairs
    (reduce
      (fn [acc a]
        (let [; using "mapcat" is like "flatmap"
              distances (mapcat (fn [b] [(f a b) [a b]]) (:rem-points acc))]
          {:distance-pairs (apply assoc (:distance-pairs acc) distances)
           :rem-points     (drop 1 (:rem-points acc))}
          ))
      {:distance-pairs (hash-map) :rem-points (drop 1 points)}
      (drop-last 1 points))))

(defn calculate-reduce-sorted-map [f points]
  (:distance-pairs
    (reduce
      (fn [acc a]
        (let [; using "mapcat" is like "flatmap"
              distances (mapcat (fn [b] [(f a b) [a b]]) (:rem-points acc))]
          {:distance-pairs (apply assoc (:distance-pairs acc) distances)
           :rem-points     (drop 1 (:rem-points acc))}
          ))
      {:distance-pairs (sorted-map) :rem-points (drop 1 points)}
      (drop-last 1 points))))

(defn calculate-reduce-transient-hashmap [f points]
  (persistent!
    (:distance-pairs
      (reduce
        (fn [acc a]
          (let [; using "mapcat" is like "flatmap"
                distances (mapcat (fn [b] [(f a b) [a b]]) (:rem-points acc))]
            {:distance-pairs (apply assoc! (:distance-pairs acc) distances)
             :rem-points     (drop 1 (:rem-points acc))}
            ))
        {:distance-pairs (transient {}) :rem-points (drop 1 points)}
        (drop-last 1 points)))))

(defn calculate-reduce-transient-vec [f points]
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
              (let [b (first rem-points)] (recur (conj! distance-pairs [(f a b) [a b]]) (drop 1 rem-points)))
              ))
          )
        {:distance-pairs (transient []) :rem-points (drop 1 points)}
        points))))

(defn calculate-fixed-array [f points]
  (let [item-count (count points)
        pair-count (/ (* item-count (- item-count 1)) 2)
        array (new ArrayList pair-count)
        ]
    (print)
    (doseq [idx-a (range 0 (dec item-count))]
           (doseq [idx-b (range (inc idx-a) item-count)
                   :let [a (get points idx-a)
                         b (get points idx-b)]]
                  (.add array [(f a b) [a b]])
                  ))
    array))

(defn calc-and-sort [map-f calc-f points]
  (let [distance-pairs (time (map-f calc-f points))
        sorted-pairs (time (sort distance-pairs))
        ]
    sorted-pairs))

(defn do-it [all-points]
  (let [
        ; 1400 ms
        ;distance-pairs (calculate-reduce-vec calc-distance all-points)
        ; 1400 ms
        ;distance-pairs (calculate-reduce-vec calc-distance-estimate all-points)
        ; wrong result
        ;distance-pairs (calculate-reduce-vec calc-distance-dummy all-points)
        ; 1100 ms
        ;distance-pairs (calculate-reduce-hashmap calc-distance all-points)
        ;distance-pairs (time (calculate-reduce-hashmap calc-distance-dummy all-points))
        ;sorted-pairs (time (sort distance-pairs))

        ; 1400 ms
        ;sorted-pairs (calc-and-sort calculate-reduce-vec calc-distance all-points)
        ; 800 ms
        sorted-pairs (calc-and-sort calculate-reduce-transient-vec calc-distance all-points)
        ; 1100 ms
        ;sorted-pairs (calc-and-sort calculate-reduce-hashmap calc-distance all-points)
        ; 1200 ms
        ;sorted-pairs (calc-and-sort calculate-reduce-transient-hashmap calc-distance all-points)
        ; 1100 ms
        ;sorted-pairs (calculate-reduce-sorted-map calc-distance all-points)
        ; does not work
        ;sorted-pairs (calculate-reduce-sorted-map calc-distance-estimate all-points)
        ; 800 ms
        ;sorted-pairs (calc-and-sort calculate-fixed-array calc-distance all-points)
        ]
    sorted-pairs))

(deftest distance-ordering
  (testing "foo"
    (let [all-data (read-input "resources/day8.txt")
          all-points (vec (map #(vec (map parse-long (string/split % #","))) all-data))
          sorted-pairs (time (do-it all-points))
          pair-count (count sorted-pairs)
          first-pair (first sorted-pairs)
          last-pair (last sorted-pairs)]
      (println pair-count)
      (println first-pair)
      (println last-pair)
      (is (= 499500 pair-count) "count")
      (is (= [[22694 62552 60289] [22731 62209 60103]] (last first-pair)) "first-pair")
      (is (= [[452 6480 3781] [92651 95352 99519]] (last last-pair)) "last-pair")
      ))
  )
