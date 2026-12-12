(ns y2026.d12
  (:require [clojure.test :as t :refer [deftest]]
            [aoc-clj-elf.debug :refer [dbg]]
            [clojure.string :as str]))

;; PROBLEM LINK https://adventofcode.com/2026/day/12


(def L -1)
(def R 1)
(def D 1000)
(def U -1000)
(def dirs [L R U D])

;; Generator Logic

(defn parse-grid [lines]
  (into {}
        (for [[r line] (map-indexed vector lines)
              [c ch]   (map-indexed vector line)
              :when    (not= ch \#)]
          [(+ c (* r D)) ch])))

;; Solution Logic

(defn make-doors [n]
  (let [mid (quot n 2)]
    (into {} (for [d dirs]
               [d (* mid (+ R D d))]))))

(def initial-steps
  {\. (into {}
            (for [d dirs]
              [d (into {} (for [e dirs :when (not= e d)] [e 1]))]))})

(defn flatten-room [room doors steps start-dir]
  (let [start-state [(doors start-dir) start-dir]]
    (loop [pq   (sorted-set [0 start-state])
           dist {}]
      (if-let [[cost [pos dir :as state]] (first pq)]
        (let [pq' (disj pq [cost state])]
          (if (contains? dist state)
            (recur pq' dist)
            (let [dist' (assoc dist state cost)
                  next-states (when-let [tile (room pos)]
                                (for [[e c] (get-in steps [tile dir])]
                                  [(+ cost c) [(+ pos e) (- e)]]))]
              (recur (into pq' next-states) dist'))))
        (into {}
              (for [[e p] doors
                    :let [exit-state [(+ p e) (- e)]]
                    :when (contains? dist exit-state)]
                [e (dist exit-state)]))))))

(defn step-level [steps rooms doors]
  (into {}
        (for [[room-id grid] rooms]
          [room-id (into {}
                         (for [dir dirs]
                           [dir (flatten-room grid doors steps dir)]))])))


;; Entry Points

(defn generator
  "The generator fn is used to parse your input into. The output of this fn will be passed into each of the solving fns"
  [input]
  (let [chunks (rest (str/split input #"Room \""))
        parsed (for [chunk chunks
                     :let [[name-token & lines] (str/split (str/trim chunk) #"\s+")
                           room-id (first name-token)
                           n       (count (first lines))]]
                 {:id   room-id
                  :n    n
                  :rec  (parse-grid (take n lines))
                  :mund (parse-grid (drop n lines))})]
    {:n    (:n (first parsed))
     :recs (into {} (map (juxt :id :rec) parsed))
     :muns (into {} (map (juxt :id :mund) parsed))}))

(defn solve-part-1
  "The solution to part 1. Will be called with the result of the generator"
  [input]
  (let [{:keys [n recs muns]} input
        doors      (make-doors n)
        room-chain (cons muns (repeat 9 recs))
        final-steps (reduce #(step-level %1 %2 doors) initial-steps room-chain)]
    (dec (get-in final-steps [\T L R]))))

(defn solve-part-2
  "The solution to part 2. Will be called with the result of the generator"
  [input])

;; Tests
;; Use tests to verify your solution. Consider using the sample data provided in the question

(deftest sample-test
  (t/is (= 2 (+ 1 1))))
