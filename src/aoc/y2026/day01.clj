
(ns aoc.y2026.day01
  (:require
   [aoc.core :refer [get-input-for-day]]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def testinput "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76")

(def input (get-input-for-day))

(defn sol1 [input]
  (->> input
   str/split-lines
   (map parse-long)
   frequencies
   (sort-by second >)
   (take 3)
   (map first)
   (apply *)))

(defn sol2 [input]
  (->> input
   str/split-lines
   (map parse-long)
   frequencies
   (sort-by second <)
   (take 3)
   (map first)
   (apply *)))

(deftest input-tests
  (testing "part 1"
    (is (= 186276 (sol1 testinput)))
    (is (= 134626765 (sol1 input)))
    (is (= 193050 (sol2 testinput)))
    (is (= 220355787 (sol2 input)))))
