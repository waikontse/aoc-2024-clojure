(ns advent-of-code-2026.week1.day3
  (:require [utils.board :as board])
  )

(def example (slurp "./resources/y2026/day3/example.txt"))
(def example1 (slurp "./resources/y2026/day3/example1.txt"))
(def input (slurp "./resources/y2026/day3/input.txt"))
(def mark \#)

(defn is-marked?
  [elem]
  (= mark elem))

(defn has-square-of-size?
  "start-x and start-y is the top left corner"
  [board start-x start-y size]
  (cond
    (<= size 0) 0
    (> (+ start-x size) (:width board)) 0
    (> (+ start-y size) (:height board)) 0
    :else
    (let [top-right (is-marked? (board/get-pos (+ start-x size) start-y board))
          bottom-left (is-marked? (board/get-pos start-x (+ start-y size) board))
          bottom-right (is-marked? (board/get-pos (+ start-x size) (+ start-y size) board))
          ]
      (if (and top-right bottom-left bottom-right) 1 0))))

(defn find-all-squares-on-point
  [board start-x start-y]
  (for [size (range 1 (:width board))]
    (has-square-of-size? board start-x start-y size))
  )

(def sample-board (board/parse-to-board (clojure.string/split-lines example)))

(defn solve-part1
  [input]
  (let [parsed-board (board/parse-to-board (clojure.string/split-lines input))
        all-marked (board/find-all-chars-in-board parsed-board mark)
        all-found-squares (->> (map (fn [[x y]] (find-all-squares-on-point parsed-board x y)) all-marked)
                               (flatten))
        ]
    (apply + all-found-squares)))

(find-all-squares-on-point sample-board 0 0)

(solve-part1 input)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Solve part 2 of the puzzle.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; need to add rotation to the count
(defn generate-rotations
  [size]
  (map vector (range size 0 -1) (range 0 size)))

(defn has-square-of-size2?
  "start-x and start-y is the top left corner"
  [board start-x start-y [x-move y-move]]
  (cond
    (<= x-move 0) 0
    (> (+ start-x x-move) (:width board)) 0
    (> (+ start-y y-move) (:height board)) 0
    :else
    (let [top-right-x-pos (+ start-x x-move)
          top-right-y-pos (+ start-y y-move)
          top-right (is-marked? (board/get-pos top-right-x-pos top-right-y-pos board))
          bottom-left (is-marked? (board/get-pos (- start-x y-move) (+ start-y x-move) board))
          bottom-right (is-marked? (board/get-pos (- top-right-x-pos y-move) (+ top-right-y-pos x-move) board))
          ]
      (if (and top-right bottom-left bottom-right) 1 0))))

(defn find-all-squares-on-point2
  [board start-x start-y]
  (for [size (range 1 (:width board))]
    (->> (generate-rotations size)
         (map #(has-square-of-size2? board start-x start-y %))
         (apply +))))

(defn solve-part2
  [input]
  (let [parsed-board (board/parse-to-board (clojure.string/split-lines input))
        all-marked (board/find-all-chars-in-board parsed-board mark)
        all-found-squares (->> (map (fn [[x y]] (find-all-squares-on-point2 parsed-board x y)) all-marked)
                               (flatten))
        ]
    (apply + all-found-squares)))

(solve-part2 input)