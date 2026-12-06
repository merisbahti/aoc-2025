
(ns aoc.y2026.day04
  (:require
   [aoc.core :refer [get-input-for-day]]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [clojure.math.combinatorics :as combo]
   [clojure.core :as c]))

(def testinput "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???")
(def input (get-input-for-day))

(def testinput2 "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r")

(let [c 3]
  (loop [remaining [1 2 3 4 5] acc []]
    (if (empty? remaining)
      (reverse acc)
      (recur  (drop c remaining) (cons (take c remaining) acc)))))

(set [1 2 3 3])
(conj nil 2)
(defn sol1 [input]
  (->> (str/split-lines input)
       (map (fn [line]
              (let [original-sequence (str/split  line #"")
                    ranges (map inc (range (count original-sequence)))]
                (->> ranges
                     (map (fn [modulo-value]
                            (loop [curr-idx 0
                                   acc {}
                                   letters original-sequence]
                              (if (empty? letters)
                                acc
                                (recur
                                 (mod (+ 1 curr-idx) modulo-value)
                                 (update acc curr-idx (fn [val] (conj val (first letters))))
                                 (rest letters))))))
                     (map vals)
                     (map (partial map (partial filter (partial not= "?"))))
                     (map (fn [seqs] (map set seqs)))
                     (filter (fn [sets] (every? (fn [set] (< (count set) 2)) sets)))
                     (first)
                     (count)))))
       (apply +)))
(str/join (str/split-lines testinput2))
(defn sol2 [input] (->>
                    (str/join (str/split-lines input))
                    (list)
                    (map (fn [line]
                           (let [original-sequence (str/split  line #"")
                                 ranges (map inc (range (count original-sequence)))]
                             (->> ranges
                                  (map (fn [modulo-value]
                                         (loop [curr-idx 0
                                                acc {}
                                                letters original-sequence]
                                           (if (empty? letters)
                                             acc
                                             (recur
                                              (mod (+ 1 curr-idx) modulo-value)
                                              (update acc curr-idx (fn [val] (conj val (first letters))))
                                              (rest letters))))))
                                  (map vals)
                                  (map (partial map (partial filter (partial not= "?"))))
                                  (map (fn [seqs] (map set seqs)))
                                  (filter (fn [sets] (every? (fn [set] (< (count set) 2)) sets)))
                                  (first)
                                  (count)))))))

(deftest input-tests
  (testing "part 1"
    (is (= 16 (sol1 testinput)))
    (is (= 7931 (sol1 input)))
    (is (= 16 (sol2 testinput2)))
    (is (= 1591 (sol2 input)))))
