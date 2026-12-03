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

(defn solve-part1
  [input]
  (let [updated-target (str "r" input)
        pairings (partition 2 1 updated-target)
        distances (map #(calc-distance (str (first %)) (str (second %))) pairings)
        ]
    (apply + distances)))

(solve-part1 "rvgyyyoooo")

;; Part 2
(defn rank
  [char]
  (cond
    (= \r char) 0
    (= \v char) 1
    (= \b char) 2
    (= \g char) 3
    (= \y char) 4
    (= \o char) 5
    :else (throw (RuntimeException. "unexpected char:" char)))
  )

(defn solve-part2
  [input]
  (let [prioritized (apply str (sort-by rank input))]
    (solve-part1 prioritized)))

(solve-part2 input)

;The program vrvbvg could be rearranged into rvvvbg, a total distance of 33.
;The program groovyyoyo could be rearranged for a total distance of 55.
;The program roygbvroygbvroygbv could be rearranged for a total distance of 103.