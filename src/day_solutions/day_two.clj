(ns day-solutions.day-two
  (:require [util]))

(defn parse-instructions
  [input-file]
  (let [file-contents (util/file-lines-by-day "two" input-file)
        instructions (first file-contents)]
    (clojure.string/split instructions #"")))

(defn color-index
  "Maps the waypoints colors ROYGBV to the integers modulo 6."
  [color]
  ({"r" 0 "o" 1 "y" 2 "g" 3 "b" 4 "v" 5}
   color))

(defn distance-to-color
  [current-color next-color]
  (let [distance (mod (- (color-index next-color)
                         (color-index current-color))
                      6)]
    (if (= distance 0)
      6
      distance)))

(defn solve-part-one
  [instructions]
  (loop [instructions instructions
         current-color "r"
         distance-traveled 0]
    (if (first instructions)
      (recur (rest instructions)
             (first instructions)
             (+ distance-traveled
                (distance-to-color current-color (first instructions))))
      distance-traveled)))
