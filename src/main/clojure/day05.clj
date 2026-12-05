(ns day05)
;fn-templates
(defn oct [x] (read-string (format "%o" x)))
(defn div [d x] (quot x d))
(defn bksp [x] (div 10 x))
(defn mul [f x] (* x f))
(defn digit [d x] (+ (* x 10) d))
(defn x->y [x y z] (read-string (clojure.string/replace (str z) (str x) (str y))))
(def inf Integer/MAX_VALUE)
;hardcoded fn-instances from input
(def buttons [oct (partial mul 9) (partial mul 5) (partial div 3) bksp (partial digit 6) (partial digit 9) (partial x->y 0 2) (partial x->y 1 9)])

(defn step [buttons visited]
  (->> (mapcat (fn [button]
                 (->> (map (fn [x] (button x)) visited)
                      (filter (fn [x] (<= x 9999)))))
               buttons)
       (into visited)))

(defn press [buttons steps]
  (->> (range steps)
       (reduce (fn [visited _]
                 (let [visited' (step buttons visited)]
                   (if (= visited' visited)
                     (reduced visited)
                     visited')))
               #{0})
       (reduce +)))

(comment
  (time (press buttons 3))
  (time (press buttons inf))
  )