(ns aoc-2025.day4a-test
  (:require [aoc-2025.day4a :refer :all]
            [clojure.string :as string]
            [clojure.test :refer :all]))

(deftest day4a
  (testing "get-search-range"
    (let [test-it (fn [expected grid row cell]
                    (is (= expected (get-search-range grid row cell))
                        (string/join " " ["case: " expected grid row cell])))]
      (test-it [{:col 1
                 :row 0}
                {:col 0
                 :row 1}
                {:col 1
                 :row 1}]
               [[1 2 3]
                [1 2 3]]
               0 0)
      (test-it [{:col 1
                 :row 0}
                {:col 2
                 :row 0}
                {:col 1
                 :row 1}]
               [[1 2 3]
                [1 2 3]]
               1 2)
      (test-it [{:col 0
                 :row 0}
                {:col 1
                 :row 0}
                {:col 2
                 :row 0}
                {:col 0
                 :row 1}
                {:col 2
                 :row 1}
                {:col 0
                 :row 2}
                {:col 1
                 :row 2}
                {:col 2
                 :row 2}]
               [[1 2 3]
                [1 2 3]
                [1 2 3]]
               1 1)
      )
    )
  (testing "is-accessible?"
    (let [test-it (fn [expected grid row cell]
                    (is (= expected (is-accessible? grid row cell))
                        (string/join " " ["case: " expected grid row cell])))]
      ;(test-it true
      ;         [["." "." "."]
      ;          ["." "@" "."]
      ;          ["." "." "."]]
      ;         1 1)
      ;(test-it true
      ;         [["@" "." "."]
      ;          ["." "@" "@"]
      ;          ["." "@" "."]]
      ;         1 1)
      (test-it false
               [["@" "." "@"]
                ["." "@" "@"]
                ["." "@" "."]]
               1 1)
      )
    )
  )
