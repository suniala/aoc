(ns aoc-2026-clj.day5a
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

(defn do-it []
  (let [buttons (keys button-lookup)
        press-results (for [
                            b1 buttons
                            b2 (cons nil buttons)
                            b3 (cons nil buttons)
                            :let [pressed (filter some? [b1 b2 b3])]
                            ]
                        {(reduce (fn [acc button] (press acc button)) 0 pressed) pressed})
        res-buttons (apply merge press-results)
        ]
    {:sequences res-buttons
     :result    (reduce + (keys res-buttons))})
  )

; 19411
(defn -main [] (println ((time (do-it)) :result)))
