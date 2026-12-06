(ns y2026.d6
  (:require [aoc-clj-elf.debug :refer [dbg]]
            [clojure.string :as str]
            [loom.graph :as g]
            [loom.alg :as alg]))

;; PROBLEM LINK https://adventofcode.com/2026/day/6

;; Generator Logic

;; Solution Logic

(defn distances-from
  [graph start]
  (into {}
        (alg/bf-traverse graph start
                         :f (fn [node _ depth] [node depth]))))

(defn cross
  [[ux uy] [vx vy]]
  (- (* ux vy) (* uy vx)))

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (let [edges (for [line (str/split-lines (str/trim input))
                    :let [[u & vs] (map parse-long (str/split line #"[-,]"))]
                    v vs]
                [u v])]
    (apply g/graph edges)))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [graph]
  (let [nodes (g/nodes graph)
        m (dec (long (Math/sqrt (count nodes))))
        
        c-start (first (filter #(= 2 (g/out-degree graph %)) nodes))
        d (distances-from graph c-start)
        
        c-adj (first (filter #(and (= 2 (g/out-degree graph %))
                                   (= m (d %)))
                             nodes))
        e (distances-from graph c-adj)]
    (first (filter #(and (= m (d %)) (= m (e %))) nodes))))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [graph]
  (let [nodes (g/nodes graph)
        m (dec (long (Math/sqrt (count nodes))))
        
        c-start (first (filter #(= 2 (g/out-degree graph %)) nodes))
        d (distances-from graph c-start)
        
        c-adj (first (filter #(and (= 2 (g/out-degree graph %))
                                   (= m (d %)))
                             nodes))
        e (distances-from graph c-adj)

        [c1 c2 c3] [[47 30] [29 59] [56 35]]
        [s1 s2 s3] (map (fn [k]
                          [(- (d k) (d 2026))
                           (- (e k) (e 2026))])
                        [1 2 3])
        w1 (cross s2 s3)
        w2 (cross s3 s1)
        w3 (cross s1 s2)
        w-sum (+ w1 w2 w3)]
    (mapv (fn [coord1 coord2 coord3]
                       (/ (+ (* w1 coord1) (* w2 coord2) (* w3 coord3))
                          w-sum))
                     c1 c2 c3)))

