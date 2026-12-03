(ns advent-of-code-2026.week1.day3
  (:require [utils.board :as board])
  )

(def example (slurp "./resources/y2026/day3/example.txt"))
(def input (slurp "./resources/y2026/day3/input.txt"))
(def mark \#)

(defn is-marked?
  [elem]
  (= mark elem))

(defn has-square-of-size?
  "start-x and start-y is the top left corner"
  [board start-x start-y size]
  ; Check if top right is marked
  ; Check if bottom left is marked
  ; Check if bottom right is marked
  (let [top-right false
        bottom-left false
        bottom-right false]
    (and top-right bottom-left bottom-right))
  )

(board/parse-to-board (clojure.string/split-lines example))
