(ns y2026.d9
  (:require [clojure.test :as t :refer [deftest]]
            [aoc-clj-elf.debug :refer [dbg]]
            [clojure.set :as set]
            [clojure.string :as str]))

;; PROBLEM LINK https://adventofcode.com/2026/day/9

(def U [-1 0])
(def D [1 0])
(def L [0 -1])
(def R [0 1])

(def dirs {\| #{U D}
           \- #{L R}
           \F #{D R}
           \7 #{D L}
           \L #{U R}
           \J #{U L}
           \. #{U D L R}
           \# #{}})

(def dirs->char (set/map-invert dirs))

(def cost {\| 2, \- 3, \F 5, \7 7, \L 11, \J 13, \. 0, \# 0})

(defn add-vec [p d]
  (mapv + p d))

(defn sub-vec [q p]
  (mapv - q p))

;; Generator Logic

;; Solution Logic

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (into {}
        (for [[r line] (map-indexed vector (str/split-lines input))
              [c ch]   (map-indexed vector line)]
          (let [pos [r c]]
            [pos (into #{} (map #(add-vec pos %)) (dirs ch))]))))

(defn follow-pipe
  [g start-a start-b]
  (loop [a start-a
         b start-b]
    (if (= 2 (count (g b)))
      (let [next-b (first (disj (g b) a))]
        (recur b next-b))
      b)))

(defn step-node
  [g p part]
  (let [nbrs (g p)]
    (if (= 2 (count nbrs))
      nbrs
      (let [valid (into #{} (filter #(contains? (g %) p)) nbrs)
            done  (into #{} (filter #(= 2 (count (g %)))) valid)]
        (cond
          (= 2 (count done))
          done

          (and (= 1 (count done)) (= part 2))
          (disj valid (follow-pipe g p (first done)))

          :else
          valid)))))

(defn propagate [g part]
  (let [next-g (reduce (fn [acc p]
                         (assoc acc p (step-node acc p part)))
                       g
                       (keys g))]
    (if (= g next-g)
      g
      (recur next-g part))))

(defn score [g]
  (reduce-kv
   (fn [total [r c] nbrs]
     (let [rel-dirs (into #{} (map #(sub-vec % [r c])) nbrs)
           ch       (dirs->char rel-dirs)]
       (+ total (* (get cost ch 0) (+ 1 r (* c 1000))))))
   0
   g))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input]
  (-> input
      (propagate 1)
      score))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input]
  (-> input
      (propagate 2)
      score))

