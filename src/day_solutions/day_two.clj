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

(defn reorder-instructions
  "Reorders the given instructions so that all instructions of the same type are together,
   with these blocks in the specified order."
  [instructions instruction-order]
  (let [instruction-counts (frequencies instructions)]
    (reduce into [] (map (fn [instruction]
                           (if (get instruction-counts instruction)
                             (repeat (get instruction-counts instruction)
                                     instruction)))
                         instruction-order))))
(def fastest-order ["r" "v" "b" "g" "y" "o"])

;; Could be far faster by just taking r*6, v*5, ..., but then it's hard-coded. I did have to
;; hard-code the reordering anyways, but the overly-general nature of this solution pleases me.
(defn solve-part-two
  [instructions]
  (solve-part-one (reorder-instructions instructions fastest-order)))
