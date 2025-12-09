(ns aoc-2025.day2a-test
  (:require [aoc-2025.day2a :refer :all]
            [clojure.test :refer :all]))

(deftest day2a
  (testing "read-input"
    (is (=
          "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,1698522-1698528,446443-446449,38593856-38593862,565653-565659,824824821-824824827,2121212118-2121212124"
          (read-input "resources/day2-sample.txt"))))
  (testing "parse-ranges"
    (is (= [] (parse-ranges [])))
    (is (= [[1 2]] (parse-ranges ["1-2"])))
    (is (= [[1 2] [89 12]] (parse-ranges ["1-2" "89-12"])))
    )
  (testing "get-sequences"
    (is (= [[1 2 3]] (get-sequences [[1 3]])))
    (is (= [[1 2 3] [89 90]] (get-sequences [[1 3] [89 90]])))
    (is (= [[5771 5772]] (get-sequences [[5771 5772]])))
    )
  (testing "rep-for-even"
    (is (= false (even-length-id-is-foobar 12 2)))
    (is (= false (even-length-id-is-foobar 1234 4)))
    (is (= false (even-length-id-is-foobar 12341235 8)))
    (is (= true (even-length-id-is-foobar 22 2)))
    (is (= true (even-length-id-is-foobar 2929 4)))
    (is (= true (even-length-id-is-foobar 19582751958275 14)))
    )
  (let [test (fn [expected-foobar id]
                (= {:id id :foobar expected-foobar} (test-foobar id)))]
    (testing "foobar"
      (is (test false 1))
      (is (test false 12))
      (is (test false 123))
      (is (test false 222))
      (is (test true 11))
      (is (test true 2222))
      (is (test true 19582751958275))
      (is (= {:id 1 :foobar false} (test-foobar 1)))
      ))
  )
