(ns aoc-2026-clj.day5a-test
  (:require [aoc-2026-clj.day5a :refer :all]
            [clojure.test :refer :all]))

(deftest day5a
  (testing "buttons"
    (let [test-it (fn [expected button screen]
                    (is (= expected (press screen button)) (str "case: " expected "/" button "/" screen)))]
      (test-it 5 :input-5 0)
      (test-it 95 :input-5 9)
      (test-it 0 :mul-6 0)
      (test-it 12 :mul-6 2)
      (test-it 0 :replace-1-9 0)
      (test-it 9 :replace-1-9 1)
      (test-it 2 :replace-1-9 2)
      (test-it 299 :replace-1-9 219)
      (test-it 994990 :replace-1-9 114110)
      (test-it 0 :oct 0)
      (test-it 173 :oct 123)
      (test-it 255 :oct 173)
      (test-it 0 :div-3 0)
      (test-it 0 :div-3 1)
      (test-it 0 :div-3 2)
      (test-it 1 :div-3 3)
      (test-it 1 :div-3 4)
      (test-it 4 :div-3 13)
      (test-it 0 :bksp 0)
      (test-it 0 :bksp 1)
      (test-it 0 :bksp 9)
      (test-it 1 :bksp 10)
      (test-it 1 :bksp 11)
      (test-it 32 :bksp 329)
      )
    )
  )