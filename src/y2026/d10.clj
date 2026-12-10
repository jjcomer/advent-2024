(ns y2026.d10
  (:require [clojure.test :as t :refer [deftest]]
            [aoc-clj-elf.debug :refer [dbg]]
            [clojure.string :as str]
            [loom.graph :as g]
            [loom.alg :as alg]))

;; PROBLEM LINK https://adventofcode.com/2026/day/10

(def W 1000)

;; Generator Logic

(defn parse-block [block]
  (let [lines (str/split-lines block)
        maze  (into {}
                    (for [[x row] (map-indexed vector lines)
                          [y ch]  (map-indexed vector row)
                          :when   (not= ch \#)]
                      [(+ x (* y W)) ch]))
        moves (into {}
                    (for [p (keys maze)]
                      [p (mapv (fn [d]
                                 (let [nxt (+ p d)]
                                   (if (contains? maze nxt) nxt p)))
                               [-1 1 (- W) W])]))]
    {:maze maze :moves moves}))

(defn build-dist-map [{:keys [maze moves]}]
  (let [shelters (vec (for [[p ch] maze :when (= ch \S)] p))
        bots     (vec (for [[p ch] maze :when (= ch \@)] p))
        graph    (g/digraph moves)
        dist     (into {}
                       (for [s shelters
                             [node _ depth] (alg/bf-traverse graph s :f vector)]
                         [node depth]))]
    {:moves moves
     :bots  bots
     :dist  dist}))

;; Solution Logic

(defn make-bot-graph
  [moves dist]
  (let [succs (fn [state]
                (if (every? #(zero? (dist %)) state)
                  [:goal]
                  (apply map vector (map moves state))))]
    (reify
      g/Graph
      (nodes [_] nil)
      (edges [_] nil)
      (has-node? [_ _] true)
      (has-edge? [_ u v] (boolean (some #{v} (succs u))))
      (successors* [_ node] (if (= node :goal) [] (succs node)))
      (out-degree [_ node] (if (= node :goal) 0 (count (succs node))))
      (out-edges [_ node] (map #(vector node %) (if (= node :goal) [] (succs node))))

      g/Digraph
      (predecessors* [_ _] nil)
      (in-degree [_ _] 0)
      (in-edges [_ _] nil))))


(defn block-part1 [{:keys [bots dist]}]
  (reduce + (map dist bots)))

(defn block-part2 [{:keys [moves bots dist]}]
  (let [graph (make-bot-graph moves dist)
        heur  (fn [state _target]
                (if (= state :goal)
                  0
                  (inc (reduce max 0 (map dist state)))))]
    (dec (alg/astar-dist graph bots :goal heur))))

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (->> (str/split input #"\n\n")
       (map (comp build-dist-map parse-block))))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input]
  (reduce *' 1 (map block-part1 input)))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input]
  (reduce *' 1 (map block-part2 input)))

