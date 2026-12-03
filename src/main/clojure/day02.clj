(ns day02)

(def input (slurp "./src/main/resources/day02.txt"))

(defn make-lookup-table [s]
  (reduce (fn [a [i c]]
            (assoc a c (into {} (rest (map-indexed (fn [idx itm] [itm idx]) (take 7 (drop i (cycle (seq s)))))))))
          {}
          (map-indexed (fn [i c] [i c]) s)))

(defn part1 [input]
  (->> (str "r" input)
       (partition 2 1)
       (map (partial get-in (make-lookup-table "roygbv")))
       (reduce +)))

(defn part2 [input]
  (->> (sort-by (zipmap "rvbgyo" (range)) input)
       (apply str)
       (part1)))

(comment
  (time (part1 input))
  (time (part2 input))
  )
