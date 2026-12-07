(ns aoc-2026-clj.day4a-test
  (:require [aoc-2026-clj.day4a :refer :all]
            [clojure.test :refer :all]))

(deftest day4a
  (testing "rep-seq"
    (is (= [1 2 3] (seq (rep-seq 1 [1 2 3]))))
    (is (= [1 1 2 2 3 3] (seq (rep-seq 2 [1 2 3]))))
    (is (= [1 1 1 2 2 2] (seq (rep-seq 3 [1 2]))))
    )
  (testing "make-combinations"
    (is (= [[1 1]
            [2 1]
            [1 2]
            [2 2]
            [1 1]
            [2 1]]
           (seq (take 6 (make-combinations [1 2] 2)))))
    (is (= [[1 1 1]
            [2 1 1]
            [1 2 1]
            [2 2 1]
            [1 1 2]
            [2 1 2]
            [1 2 2]
            [2 2 2]
            [1 1 1]
            [2 1 1]]
           (seq (take 10 (make-combinations [1 2] 3)))))
    (is (= [[1]
            [2]
            [3]
            [1]
            [2]
            [3]]
           (seq (take 6 (make-combinations [1 2 3] 1)))))
    )
  (testing "make-patterns"
    (is (= '([1 1]
             [2 1]
             [1 2]
             [2 2]
             [1 1 1]
             [2 1 1]
             [1 2 1]
             [2 2 1]
             [1 1 2]
             [2 1 2]
             [1 2 2]
             [2 2 2]
             [1 1 1 1])
           (seq (take 13 (make-patterns 2 [1 2])))))
    )
  (testing "pattern-match?"
    (is (= true (pattern-match? "rgb" "rgbrgb")))
    (is (= true (pattern-match? "rgb" "rgbrg")))
    (is (= false (pattern-match? "rg" "rgbrg")))
    (is (= true (pattern-match? "rg" "rg")))
    (is (= true (pattern-match? "rgb" "r?br??")))
    )
  (testing "find-it"
    (let [test-it (fn [expected barcode]
                    (is (= expected (find-it barcode)) (str "case: " expected "/" barcode)))]
      (test-it "rgb" "rgbrgbrgbr")
      (test-it "vr" "?rv")
      (test-it "ooyvo" "o??v???y")
      (test-it "bvbg" "??bg?v??")
      (test-it "b" "??b?????")
      (test-it "r" "???")
      (test-it "r" "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r")
      )
    )
  )