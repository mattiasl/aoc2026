(ns day01
  (:require [clojure.string :refer [split]]))

(def input (split (slurp "./src/main/resources/day01.txt") #"\n"))

(defn part1-and-2 [f input]
  (->> (map read-string input)
       (frequencies)
       (sort-by val)
       (f 3)
       (keys)
       (reduce *)))

(comment
  (time (part1-and-2 take-last input))
  (time (part1-and-2 take input))
  )
