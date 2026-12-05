(ns y2026.d5
  (:require [aoc-clj-elf.debug :refer [dbg]]
            [clojure.string :as str]
            [clojure.math :as math]
            [clojure.set :as set]))

;; PROBLEM LINK https://adventofcode.com/2026/day/5

;; Generator Logic

(defn compile-buttons [button-str]
  (mapv (fn [b]
          (let [inner    (subs b 1 (dec (count b)))
                n        (count inner)
                first-ch (first inner)
                last-ch  (last inner)
                digit    (when (or (= n 1) (#{\* \/} first-ch))
                           (Character/digit last-ch 10))
                s1       (str first-ch)
                s2       (str last-ch)]
            (cond
              (= n 1)         (fn [d] (+ (* d 10) digit))
              (= first-ch \*) (fn [d] (* d digit))
              (= first-ch \/) (fn [d] (math/floor-div (long d) (long digit)))
              (= first-ch \b) (fn [d] (math/floor-div (long d) 10))
              (= first-ch \o) (fn [d] (parse-long (Long/toOctalString d)))
              :else           (fn [d] (parse-long (str/replace (str d) s1 s2))))))
        (str/split (str/trim button-str) #"\s+")))

;; Solution Logic

(defn press-all [buttons num]
  (map #(% num) buttons))

(defn press-buttons [buttons presses]
  (loop [press 0
         seen #{0}
         to-press #{0}]
    (if (= press presses)
      seen
      (let [new-nums (into #{}
                           (comp (mapcat #(press-all buttons %))
                                 (filter #(and (<= % 9999)
                                               (not (seen %)))))
                           to-press)]
        (recur (inc press)
               (set/union new-nums seen)
               new-nums)))))

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (compile-buttons input))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input]
  (reduce + (press-buttons input 3)))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input]
  (reduce + (press-buttons input 1000)))

