(ns y2026.d3
  (:require [clojure.test :as t :refer [deftest]]
            [clojure.string :as str]
            [clojure.set :as set]
            [clojure.math :as math]))

;; PROBLEM LINK https://adventofcode.com/2026/day/3

;; Generator Logic

;; Solution Logic

(defn find-squares [grid]
  (for [[a b :as p1] grid
        [c d] (disj grid p1)
        :when (set/subset? #{[(- (+ a d) b)
                              (- (+ b a) c)]
                             [(- (+ c d) b)
                              (- (+ d a) c)]}
                           grid)]
    (if (= a c) 1 0)))

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (into #{} (for [[x line] (map-indexed vector (str/split-lines input))
                  [y c] (map-indexed vector line)
                  :when (= c \#)]
              [x y])))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input]
  (math/floor-div (reduce + (find-squares input))
                  2))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input]
  (math/floor-div (count (find-squares input))
                  4))

;; Tests
;; Use tests to verify your solution. Consider using the sample data provided in the question

(deftest sample-test
  (t/is (= 2 (+ 1 1))))
