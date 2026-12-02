(ns advent-of-code-2026.week1.day2)

(def example (slurp "./resources/y2026/day2/example.txt"))
(def input (slurp "./resources/y2026/day2/input.txt"))

(def color-order (str "roygbv" "roygbv"))

(defn calc-distance
  [from to]
  (let [start (clojure.string/index-of color-order from)
        end (-> (subs color-order (inc start))
                (clojure.string/index-of to))]
    (inc end)))

(def calc-distance-memo (memoize calc-distance))

(defn solve-part1
  [input]
  (let [updated-target (str "r" input)
        pairings (partition 2 1 updated-target)
        distances (map #(calc-distance (str (first %)) (str (second %))) pairings)
        ]
    (apply + distances)))

(solve-part1 input)

;; Part 2