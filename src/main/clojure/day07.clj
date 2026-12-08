(ns day07
  (:require [clojure.string :refer [split]]))

(def input (split (slurp "./src/main/resources/day07.txt") #"\n"))

(defn between? [instr] (clojure.string/includes? instr "between"))
(defn relative? [instr] (clojure.string/includes? instr "from"))

(defn get-coords [lookup node]
  (let [instr (lookup node)]
    (println node instr)
    (cond (relative? instr)
          (let [[_ _ dx dy from] (re-find #"(\w+) is ([+-]\d+),([+-]\d+) from (\w+)" instr)]
            (map + (map read-string [dx dy]) (get-coords lookup from)))

          (between? instr)
          (let [[_ _ a b] (re-find #"(\w+) is between (\w+) and (\w+)" instr)]
            (map (fn [a b] (quot (+ a b) 2)) (get-coords lookup a) (get-coords lookup b)))

          :else
          (let [[_ _ x y] (re-find #"(\w+) is at (\d+),(\d+)" instr)]
            [(read-string x) (read-string y)]))))

(defn part1 [input]
  (-> (reduce (fn [a instr] (assoc a (second (re-find #"(\w+) .*" instr)) instr)) {} input)
      (get-coords "SHOVEL")))

(comment
  (time (part1 input))
  ; TODO solve part2
  )