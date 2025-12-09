(ns aoc-2025.day2b-test
  (:require [aoc-2025.day2b :refer :all]
            [clojure.test :refer :all]))

(deftest day2b
  (testing "has-repeating-part?"
    (is (= false (has-repeating-part? "12" 2 1)))
    (is (= false (has-repeating-part? "121" 3 1)))
    (is (= false (has-repeating-part? "121212" 6 3)))
    (is (= true (has-repeating-part? "11" 2 1)))
    (is (= true (has-repeating-part? "121212" 6 2)))
    (is (= true (has-repeating-part? "123123123123" 12 3)))
    (is (= true (has-repeating-part? "123123123123" 12 6)))
    )
  (testing "test-foobar"
    (let [test-it (fn [expected id] (is (= expected (test-foobar id)) (str "case: " id)))]
      (test-it false 12)
      (test-it false 112)
      (test-it true 11)
      (test-it true 111)
      (test-it true 1111)
      (test-it true 1212)
      (test-it true 121212)
      (test-it true 123123123123123)
      )
    )
  )
