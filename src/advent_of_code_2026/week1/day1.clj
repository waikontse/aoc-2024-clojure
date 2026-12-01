(ns advent-of-code-2026.week1.day1)

(def example (slurp "./resources/y2026/day1/example.txt"))
(def input (slurp "./resources/y2026/day1/input.txt"))

(defn parse-raw-lines-to-ints
  "docstring"
  [raw-lines]
  (map #(Integer/parseInt %) (clojure.string/split-lines raw-lines)))


(frequencies (parse-raw-lines-to-ints example))

(defn solve-part-1
  [input]
  (let [parsed-int (parse-raw-lines-to-ints input)
        frequency-map (frequencies parsed-int)]

    ))

