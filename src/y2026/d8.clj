(ns y2026.d8
  (:require [clojure.test :as t :refer [deftest]]
            [aoc-clj-elf.debug :refer [dbg]]
            [clojure.string :as str]))

;; PROBLEM LINK https://adventofcode.com/2026/day/8

;; Generator Logic

;; Solution Logic


(defn trace-index [p l]
  (if (<= p l)
    p
    (let [p (- p l)
          c (Math/round (Math/sqrt (* 2.0 p)))
          next-p (+ (- (quot (* c (inc c)) 2) p) c)]
      (recur next-p l))))

(defn letter-at [seed l p]
  (let [orig-idx (trace-index p l)]
    (nth seed (dec orig-idx))))

(defn extract-slice [seed start length]
  (let [lookup (partial letter-at seed (count seed))]
    (->> (range start (+ start length))
         (map lookup)
         (apply str))))

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (let [[seed & nums] (->> input
                           str/split-lines
                           (map #(last (str/split % #"\s+"))))
        [start length] (map parse-long nums)]
    {:seed seed
     :start start
     :length length}))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [{:keys [seed start length]}]
  (extract-slice seed start length))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [{:keys [seed start length]}]
  (extract-slice seed (+ start 100000000000000) length))

