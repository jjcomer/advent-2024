(ns y2026.d11
  (:require [clojure.test :as t :refer [deftest]]
            [aoc-clj-elf.debug :refer [dbg]]
            [clojure.string :as str]))

;; PROBLEM LINK https://adventofcode.com/2026/day/11

;; Generator Logic

;; Solution Logic

(defn parse-instruction [line]
  (let [[expr cond-expr] (str/split line #" if ")
        op-fn (condp re-matches expr
                #"acc = acc \+ (-?\d+)" :>> (fn [[_ x]]
                                              (let [n (parse-long x)]
                                                #(+ % n)))
                #"acc = (-?\d+) - acc"  :>> (fn [[_ x]]
                                              (let [n (parse-long x)]
                                                #(- n %))))
        pred  (when cond-expr
                (condp re-matches cond-expr
                  #"acc < (-?\d+)" :>> (fn [[_ y]]
                                         (let [n (parse-long y)]
                                           #(< % n)))
                  #"acc > (-?\d+)" :>> (fn [[_ y]]
                                         (let [n (parse-long y)]
                                           #(> % n)))))]
    (if pred
      (fn [acc] (if (pred acc) (op-fn acc) acc))
      op-fn)))


(defn parse-line [line]
  (let [[x op y _ _ cmp z] (drop 2 (str/split (str/trim line) #"\s+"))]
    (cond-> {:op  (keyword op)
             :val (parse-long (if (= op "+") y x))}
      cmp (assoc :cmp (keyword cmp)
                 :cut (+ (parse-long z) (if (= cmp ">") 1 0))))))


(defn invert-step [bounds {:keys [op val cmp cut]}]
  (let [prev (case op
               :+ (mapv #(- % val) bounds)
               :- (mapv #(- (inc val) %) (rseq bounds)))]
    (if-not cmp
      prev
      (let [[left-src right-src] (if (= cmp :>) [bounds prev] [prev bounds])
            left  (filterv #(< % cut) left-src)
            right (filterv #(> % cut) right-src)
            mid   (if (odd? (+ (count left) (count right))) [cut] [])]
        (into left (concat mid right))))))

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (str/split-lines input))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input]
  (->> input
       (map parse-instruction)
       (reduce (fn [acc step] (step acc)) 2026)))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input]
  (let [instructions (->> input
                          (map parse-line)
                          reverse)
        final-bounds (reduce invert-step [2026 2027] instructions)]
    (->> final-bounds
         (partition 2)
         (map (fn [[start end]] (- end start)))
         (reduce +))))

