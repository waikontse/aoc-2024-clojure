(ns advent-of-code-2026.week1.day4)

(def example (slurp "./resources/y2026/day4/example.txt"))
(def example2 (slurp "./resources/y2026/day4/example2.txt"))
(def input (slurp "./resources/y2026/day4/input.txt"))
(def wildcard \?)

(defn clean-and-transform-to-map
  [lines]
  (->> (map-indexed (fn [idx itm] [idx itm]) lines)
       (filter (fn [[_ itm]] (not= wildcard itm)))
       (flatten)
       (apply hash-map)))

(defn char-collides-at-pos?
  [key val length map]
  (let [modulo-pos (mod key length)
        val-in-map (get map modulo-pos)]
    (not= val-in-map val)))

(defn fill-gaps-for-length
  [length xs]
  (reduce (fn [coll [key val]]
            (if (contains? coll (mod key length))
              coll
              (assoc coll (mod key length) val)))
          xs
          xs))

(defn has-collisions-for-length?
  [length xs]
  (let [filled-gaps (fill-gaps-for-length length xs)]
    (some (fn [[k v]] (char-collides-at-pos? k v length filled-gaps)) filled-gaps)))

(defn get-min-char-count
  [line]
  (let [line-to-char-map (clean-and-transform-to-map line)]
    (loop [has-collisions? false
           count 0]
      (if (nil? has-collisions?)
        count
        (recur (has-collisions-for-length? (inc count) line-to-char-map) (inc count))))))

(defn solve-part1
  [raw-lines]
  (let [split-lines (clojure.string/split-lines raw-lines)
        min-lengths (map #(get-min-char-count %) split-lines)]
    (reduce + min-lengths)))

(defn solve-part2
  [raw-lines]
  (let [combined-raw-lines (->> (clojure.string/split-lines raw-lines)
                                (reduce str))
        min-length (get-min-char-count combined-raw-lines)]
    min-length))

(solve-part1 input)
(solve-part2 input)