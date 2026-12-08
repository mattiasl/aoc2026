(ns day08)

(defn added-chars-after-step [step] (quot (* step (inc step)) 2))

(defn get-step-by-pos [char-pos]
  (loop [step (long (/ (dec (Math/sqrt (inc (* 8.0 char-pos)))) 2))]
    (cond
      (> (added-chars-after-step step) char-pos) (recur (dec step))
      (<= (added-chars-after-step (inc step)) char-pos) (recur (inc step))
      :else step)))

(defn get-pass-char-at-index [seed index]
  (let [length (count seed)]
    (loop [index index]
      (if (< index length)
        (get seed index)
        (let [char-pos (- index length)
              step (get-step-by-pos char-pos)
              rel-char-pos (- char-pos (added-chars-after-step step))
              index' (- (* 2 step) rel-char-pos)]
          (recur index'))))))

(defn generate-password [seed start length]
  (->> (map (fn [x] (get-pass-char-at-index (vec seed) (+ (dec start) x))) (range length))
       (clojure.string/join)))

(comment
  (generate-password "kjfvqbtp" 1506 16)
  (generate-password "kjfvqbtp" 100000000001506 16)
  )