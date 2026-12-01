(ns advent-of-code-2026.week1.day1
  (:require [clojure.data.priority-map :refer [priority-map]]))

(def example (slurp "./resources/y2026/day1/example.txt"))
(def input (slurp "./resources/y2026/day1/input.txt"))

(defn solve
  [input fn]
  (->> (map #(Integer/parseInt %) (clojure.string/split-lines input))
       (frequencies)
       (into (priority-map))
       (fn 3)
       (keys)
       (apply *)))

(solve input take-last)
(solve input take)