(ns y2026.d4
  (:require [clojure.string :as str]))

;; PROBLEM LINK https://adventofcode.com/2026/day/4

;; Generator Logic

;; Solution Logic

(defn num-instructions [word]
  (first
    (for [i (iterate inc 1)
          :when (every? (fn [j]
                          (<= (count (disj (set (take-nth i (subvec word j))) \?))
                              1))
                        (range i))]
      i)))


;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  ([input]
   (->> input
        str/split-lines
        (map #(into [] %)))))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input]
  (transduce (map num-instructions) + input))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input]
  (num-instructions (into [] cat input)))

