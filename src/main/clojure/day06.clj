(ns day06
  (:require [clojure.string :refer [split]]))

(def input (split (slurp "./src/main/resources/day06.txt") #"\n"))

(defn make-graph [input]
  (reduce (fn [grid row]
            (let [[x & xs] (map read-string (re-seq #"\d+" row))]
              (reduce (fn [g n]
                        (-> (update g x (fnil conj #{}) n)
                            (update n (fnil conj #{}) x)))
                      grid xs)))
          {} input))

(defn nodes-with-degree [grid n]
  (->> (filter (fn [[_ v]] (= (count v) n)) grid)
       (map first)))

(defn first-row [grid]
  (let [start (first (nodes-with-degree grid 2))]
    (loop [row [start]
           visited (set row)]
      (let [nxt (->> (grid (peek row))
                     (remove (fn [x] (or (visited x) (= 4 (count (grid x))))))
                     (first))
            row' (conj row nxt)]
        (if (= 2 (count (grid nxt)))
          row'
          (recur row' (conj visited nxt)))))))

(defn rows [grid]
  (let [row0 (first-row grid)]
    (reduce (fn [rows _]
              (let [last-two-rows (into #{} (flatten (take-last 2 rows)))
                    new-row (reduce (fn [row above]
                                      (let [id (->> (grid above)
                                                    (remove last-two-rows)
                                                    (first))]
                                        (conj row id)))
                                    [] (last rows))]
                (conj rows new-row)))
            [row0] (range (dec (count row0))))))

(defn coordinates [grid ids]
  (into (sorted-map) (for [[y row] (map-indexed vector grid)
                           [x id] (map-indexed vector row)
                           :when (contains? ids id)]
                       [id [x y]])))

(defn mirror [m]
  (map reverse m))

(defn transpose [m]
  (apply mapv vector m))

(defn rotate-90-clockwise [n grid]
  (reduce (fn [a _] (->> (transpose a)
                         (mirror))) grid (range n)))

(defn part1 [input]
  (let [grid (->> (make-graph input)
                  (rows))
        middle (quot (count grid) 2)]
    (-> (nth grid middle)
        (nth middle))))

(defn part2 [input]
  (let [facts {1 [47 30] 2 [29 59] 3 [56 35]}
        poi (set (conj (keys facts) 2026))
        grid (rows (make-graph input))]
    (->> (map (fn [f] (coordinates (f grid) poi))
              (for [n (range 4) f [identity mirror]]
                (comp (partial rotate-90-clockwise n) f)))
         (filter (fn [x] (= 1 (count (->> (select-keys x (keys facts))
                                          (mapv (fn [[k v]] (mapv - (facts k) v)))
                                          (into #{}))))))
         (map (fn [x] (->> (mapv - (facts 1) (x 1))
                           (mapv + (x 2026))))))))
(comment
  (time (part1 input))
  (time (part2 input))
  )
