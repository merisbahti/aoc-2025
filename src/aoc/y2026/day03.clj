
(ns aoc.y2026.day03
  (:require
   [aoc.core :refer [get-input-for-day]]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def one-square-maps

  ["#...#
.....
.....
.....
#...#",
   ".#..#
.....
.....
.#..#
.....",
   ".....
.....
.##..
.##..
....."])

(def two-square-maps

  ["#..#
.##.
.##.
#..#"
   "#...#
.....
..#.#
.....
#.#.#"
   "#...#..
.......
..#...#
.......
#...#..
.......
..#...#"
   ".##..
.##.#
.....
#.##.
..##."])
(def five-square-maps ["#.#.#
.....
#.#.#
.....
#.#.#"])
(def thirty-square-maps ["#####
#####
#####
#####
#####"])

(def testinput "")
(defn parse-points [input]
  (->>
   (map-indexed
    (fn [y row] (map-indexed (fn [x c] (list x y c)) (str/split row  #"")))
    (str/split-lines input))
   (mapcat identity)
   (filter (fn [[_ _ z]] (= "#" z)))
   (map (partial drop-last 1))
   (into #{})))

(def input (get-input-for-day))

(defn sol1 [input]
  (let [all-points
        (->> input
             (parse-points))]

    (->> all-points
         (map (fn [[point-x point-y :as point]]
                (let [x-matches
                      (filter (fn [[cx cy]] (and (= cx point-x) (> cy point-y))) all-points)

                      xy-candidates (map (fn [[cx cy]] [[point-x point-y]
                                                        [cx cy]
                                                        [(+ point-x (- cy point-y)) point-y]
                                                        [(+ cx (- cy point-y)) cy]])
                                         x-matches)]

                  xy-candidates)))
         (mapcat identity)
         (filter (partial every? all-points))
         count)))
(defn sol2 [input] nil)

(deftest input-tests
  (testing "part 1"
    (is (every? (partial = 1) (map sol1 one-square-maps)))
    (is (every? (partial = 2) (map sol1 two-square-maps)))
    (is (every? (partial = 5) (map sol1 five-square-maps)))
    (is (every? (partial = 30) (map sol1 thirty-square-maps)))
    (is (= 273 (sol1 input)))
    (is (= nil (sol2 testinput)))
    (is (= nil (sol2 input)))))
