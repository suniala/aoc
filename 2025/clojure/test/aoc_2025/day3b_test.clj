(ns aoc-2025.day3b-test
  (:require [aoc-2025.day3b :refer :all]
            [clojure.test :refer :all]))

(deftest day3b
  (testing "find-max-battery"
    (let [joltage-idxs (get-idxs "818181911112111")
          test-it (fn [expected prev position target-size]
                    (is (= expected ((find-max-battery joltage-idxs prev position target-size) :joltage))
                        (str "case: " expected " " prev " " position " " target-size)))]
      (test-it "8" nil 0 12)
      (test-it "8" {:idx 0} 1 12)
      (test-it "8" {:idx 1} 2 12)
      (test-it "9" {:idx 2} 3 12)
      )
    )
  (testing "find-max-joltage"
    (let [test-it (fn [expected bank target-size]
                    (is (= expected (find-max-joltage bank target-size))
                        (str "case: " expected " " bank " " target-size)))]
      (test-it 91 "81818191" 2)
      (test-it 891 "81818191" 3)
      (test-it 8891 "81818191" 4)
      (test-it 92 "818181911112111" 2)
      (test-it 921 "818181911112111" 3)
      (test-it 9211 "818181911112111" 4)
      (test-it 911112111 "818181911112111" 9)
      (test-it 8911112111 "818181911112111" 10)
      (test-it 88911112111 "818181911112111" 11)
      (test-it 888911112111 "818181911112111" 12)
      )
    )
  )
