(ns day-solutions.day-three
  (:require [util]))

;; Takes the lines (not file) for ease of testing extra examples
(defn parse-forest
  [forest-lines]
  (let [forest-lines (into [] forest-lines)
        width (count (first forest-lines))
        height (count forest-lines)]
    (letfn [(check-for-tree [trees position forest-value]
              (if (= \# forest-value)
                (assoc-in trees position true)
                trees))]
            (util/collect-literal-grid forest-lines
                                       width
                                       height
                                       check-for-tree
                                       {:width width
                                        :height height}))))

(defn tree-square-at?
  "Checks for a tree square of the given side-length with it's top-left corner
   located at the given position."
  [forest [x-pos y-pos :as position] size]
  (and (get-in forest position)
       (get-in forest [x-pos (+ y-pos size)])
       (get-in forest [(+ x-pos size) (+ y-pos size)])
       (get-in forest [(+ x-pos size) y-pos])))

(defn tree-squares-at
  "Returns the number of tree squares with their top-left corner at the given
   position."
  [forest [x-pos y-pos :as position]]
  (let [max-size (max (- (:width forest) x-pos)
                      (- (:height forest) y-pos))]
    (count (filter identity (map (partial tree-square-at? forest position)
                                 (range 1 (inc max-size)))))))

(defn solve-part-one
  "A lazy brute-force check for all possible tree squares."
  [forest]
  (util/collect-imaginary-grid (:width forest)
                               (:height forest)
                               (fn [sum position]
                                 (+ sum (tree-squares-at forest position)))
                               0))
