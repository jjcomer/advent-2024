(ns y2026.d2
  (:require [clojure.string :as str]))

;; PROBLEM LINK https://adventofcode.com/2026/day/2

;; Generator Logic
(def colours {\r 6 \o 1 \y 2 \g 3 \b 4 \v 5})

;; Solution Logic

(defn step [pos x]
  (+ pos 6 (- (mod (- (+ pos 6) x) 6))))

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (mapv colours (str/trim input)))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input] 
  (reduce step
          0
          input))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input]
  (reduce step
          0
          (-> input sort reverse)))
