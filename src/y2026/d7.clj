(ns y2026.d7
  (:require [clojure.test :as t :refer [deftest]]
            [aoc-clj-elf.debug :refer [dbg]]
            [clojure.string :as str]))

;; PROBLEM LINK https://adventofcode.com/2026/day/7

(defn p+ [a b] (mapv + a b))
(defn p- [a b] (mapv - a b))
(defn p* [k p] (mapv #(* k %) p))
(def origin [0 0])

;; Generator Logic

(defn parse-point
  [s]
  (if-let [[_ x y] (re-matches #"([+-]?\d+),([+-]?\d+)" s)]
    [(parse-long x) (parse-long y)]))

(defn equation
  [const & var-coeffs]
  {:const  const
   :coeffs (->> (partition 2 var-coeffs)
                (reduce (fn [m [v c]] (update m v (fnil + 0) c)) {})
                (into {} (remove (comp zero? val))))})

(defn parse-line [line]
  (condp re-matches (str/replace (str/trim line) #"\s+" " ")
    #"(\w+) is at (\S+)"
    :>> (fn [[_ a p]] (equation (parse-point p) a 1))

    #"(\w+) is (\S+) from (\w+)"
    :>> (fn [[_ a p b]] (equation (parse-point p) a 1 b -1))

    #"(\w+) is between (\w+) and (\w+)"
    :>> (fn [[_ a b c]] (equation origin a 2 b -1 c -1))))

;; Solution Logic

(defn normalise
  [pivot {:keys [coeffs const]}]
  (let [s (get coeffs pivot)]
    {:coeffs (update-vals coeffs #(/ % s))
     :const  (p* (/ 1 s) const)}))

(defn eliminate
  [pivot row {:keys [coeffs const] :as eq}]
  (if-let [factor (get coeffs pivot)]
    {:coeffs (reduce-kv (fn [m v c]
                          (let [c' (- (get m v 0) (* factor c))]
                            (if (zero? c') (dissoc m v) (assoc m v c'))))
                        coeffs
                        (:coeffs row))
     :const  (p- const (p* factor (:const row)))}
    eq))

(defn solve
  [eqs]
  (reduce (fn [eqs i]
            (if-let [pivot (first (keys (:coeffs (eqs i))))]
              (let [row (normalise pivot (eqs i))]
                (mapv (fn [j eq] (if (= i j) row (eliminate pivot row eq)))
                      (range)
                      eqs))
              eqs))
          (vec eqs)
          (range (count eqs))))

(defn value-of
  [solved var]
  (some (fn [{:keys [coeffs const]}]
          (when (= coeffs {var 1}) const))
        solved))

;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (->> input
       str/split-lines
       (map parse-line)))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input]
  (-> input
      solve
      (value-of "SHOVEL")))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input]
  (-> input
      solve
      (value-of "X")))

