
(ns aoc.y2026.day02
  (:require
   [aoc.core :refer [get-input-for-day]]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def pattern-start (str/split "roygbv" #""))
(def infinte-list-start (->>
                            pattern-start
                             repeat
                             flatten))
(def testinput "obbvb")
(def testinput1 "roygbv")
(def testinput2 "vbgyor")
(def testinput3 "vvvvvv")
(def input (get-input-for-day))

(def dist-map (->> (range (count pattern-start))
     (map
      (fn [start-index]
        (let [start-pattern (drop start-index infinte-list-start)
              remaining-pattern (take (+ 1 (count pattern-start)) start-pattern)
              start-letter (first remaining-pattern)
              remaining-letters (drop 1 remaining-pattern)]
              [start-letter (into {} (map-indexed (fn [x y] [y (inc x)]) remaining-letters))]
          )))
     (into {})


     ))
(def order (assoc (into {} (map-indexed (fn [x y] [y (- x)]) pattern-start)) "r" -6))



(defn sol1 [input] (->>
 (loop [steps 0
       program (str/split input #"")
       from "r"
        ]
   (if
    (empty? program)
     steps
     (let [
           next-program (drop 1 program)
           to (first program)
           cost ((dist-map from) to)]
       (recur (+ steps cost)  next-program to))))))
(defn sol2 [input]
  (sol1 (apply str (sort-by order (str/split input #"" )))))

(deftest input-tests
  (testing "part 1"
    (is (= 11 (sol1 testinput1)))
    (is (= 30 (sol1 testinput2)))
    (is (= 35 (sol1 testinput3)))
    (is (= 3969 (sol1 input)))
    (is (= 33 (sol2 "vrvbvg")))
    (is (= 55 (sol2 "groovyyoyo")))
    (is (= 103 (sol2 "roygbvroygbvroygbv")))
    (is (= 6463 (sol2 input)))))
