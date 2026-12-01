(ns y2026.d1
  (:require [clojure.test :as t :refer [deftest]]
            [clojure.string :as str]))

;; PROBLEM LINK https://adventofcode.com/2026/day/1

;; Generator Logic

;; Solution Logic

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (->> input
       str/split-lines
       (mapv parse-long)))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input]
    (let [sorted (sort-by second (seq (frequencies input)))]
    (transduce (comp (take 3)
                     (map first))
               *
               (reverse sorted))))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input]
    (let [sorted (sort-by second (seq (frequencies input)))]
    (transduce (comp (take 3)
                     (map first))
               *
               sorted)))

;; Tests
;; Use tests to verify your solution. Consider using the sample data provided in the question

(deftest sample-test
  (t/is (= 2 (+ 1 1))))
