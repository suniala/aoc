(ns aoc-2026-clj.day5b
  (:require [clojure.string :as string]))

; [5] [*6] [1->9] [oct] [/3] [3] [*7] [bksp] [0->9]
(def button-lookup
  {
   :input-5     (fn [i] (+ (* i 10) 5))
   :mul-6       (fn [i] (* i 6))
   :replace-1-9 (fn [i] (parse-long (string/replace (str i) "1" "9")))
   :oct         (fn [i] (parse-long (Integer/toOctalString i)))
   :div-3       (fn [i] (Math/divideExact i 3))
   :input-3     (fn [i] (+ (* i 10) 3))
   :mul-7       (fn [i] (* i 7))
   :bksp        (fn [i] (Math/divideExact i 10))
   :replace-0-9 (fn [i] (parse-long (string/replace (str i) "0" "9")))
   })

(defn press [curr button]
  ((button button-lookup) curr))

(defn resolve-numbers [transitions]
  (loop [numbers #{0}                                       ; 0 is initial value in the display
         rem transitions]
    (println (count numbers) (count rem))
    (let [reachables (group-by (fn [t]
                                 (contains? numbers (first t)))
                               rem)
          new-numbers (map second (reachables true))
          next-numbers (apply conj numbers new-numbers)
          next-rem (reachables false)]
      (if (empty? new-numbers)
        numbers
        (recur next-numbers
               next-rem)))))

(defn do-it []
  (let [buttons (keys button-lookup)
        transitions (apply concat                           ; flatten one level with "apply concat"
                           (map (fn [button]
                                  (filter (fn [t]
                                            (and
                                              (< (second t) 10000)
                                              (not= (first t) (second t))))
                                          (map (fn [from]
                                                 [from (press from button)])
                                               (range 0 10000))))
                                buttons))
        numbers (resolve-numbers transitions)
        ]
    {:numbers numbers
     :result  (reduce + numbers)})
  )

; 40602650
(defn -main [] (println ((time (do-it)) :result)))
