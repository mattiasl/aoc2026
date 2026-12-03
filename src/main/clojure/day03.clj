(ns day03
  (:require [clojure.string :refer [split]]
            [clojure.math.combinatorics :refer [combinations]]))

(def input (split (slurp "./src/main/resources/day03.txt") #"\n"))

(defn make-forrest [input]
  (set (for [[y row] (map-indexed vector input)
             [x ch] (map-indexed vector row)
             :when (= \# ch)]
         [x y])))

(defn square? [forrest c]
  (let [[[x1 y1] [x2 y2]] (sort c)
        [dx dy] [(- x2 x1) (- y2 y1)]]
    (and (= dx dy)                                          ;actual square
         (pos? dx) (pos? dy)                                ;correct diagonal corners
         (contains? forrest [(+ x1 dx) y1])                 ;top right
         (contains? forrest [x1 (+ y1 dy)]))))              ;bottom left

(defn part1 [input]
  (let [forrest (make-forrest input)]
    (->> (combinations forrest 2)
         (filter (partial square? forrest))
         (count))))

(defn rotated-square-candidate [[[x1 y1] [x2 y2]]]
  (let [[dx dy] [(- x2 x1) (- y2 y1)]]
    (into #{} [[x1 y1] [x2 y2] [(- x1 dy) (+ y1 dx)] [(- x2 dy) (+ y2 dx)]])))

(defn part2 [input]
  (let [forrest (make-forrest input)]
    (->> (combinations forrest 2)
         (map rotated-square-candidate)
         (filter (fn [x] (every? forrest x)))
         (distinct)
         (count))))

(comment
  (time (part1 input))
  (time (part2 input))
  )
