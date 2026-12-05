(ns day04
  (:require [clojure.string :refer [split]]))

(def input (split (slurp "./src/main/resources/day04.txt") #"\n"))

(defn fuzzy-match? [x]
  (<= (count (remove #{\?} (set x))) 1))

(defn transpose [m]
  (apply map vector m))

(defn get-min-instr-count [barcode]
  (->> (range 1 (inc (count barcode)))
       (map (fn [n]
              (let [parts (partition n n (repeat \?) barcode)]
                (when (every? fuzzy-match? (transpose parts))
                  n))))
       (remove nil?)
       (first)))

(defn part1 [input]
  (->> (map get-min-instr-count input)
       (reduce +)))

(defn part2 [input]
  (->> (apply str input)
       (get-min-instr-count)))

(comment
  (time (part1 input))
  (time (part2 input))
  )