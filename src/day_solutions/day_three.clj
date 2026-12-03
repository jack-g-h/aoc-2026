(ns day-solutions.day-three
  (:require [util]
            [clojure.core.matrix :as matrix]))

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

(defn movement-90-clockwise
  "Takes a given movement vector in 2D and rotates it 90 degrees clockwise."
  [movement]
  (mapv int (matrix/mmul [[0 -1] [1 0]] movement)))

(defn angled-tree-square-at?
  "Checks for a (sigh) *angled* tree square with initial corner at the given location.
   Assumes that the provided movement is clockwise."
  [forest position movement]
  (let [second-corner (matrix/add position movement)
        third-corner (matrix/add second-corner (movement-90-clockwise movement))
        fourth-corner (matrix/add third-corner (util/repeat-application movement-90-clockwise
                                                                        movement
                                                                        2))
        corners [position second-corner third-corner fourth-corner]]
    (every? identity (map (partial get-in forest) corners))))

(defn angled-tree-squares-at
  "Returns the number of angled tree squares with initial corner at the given position."
  [forest [x-pos y-pos :as position]]
  (let [max-x-movement (- (:width forest) x-pos)
        max-y-movement (- (:height forest) y-pos)
        movements (util/cartesian-product (range 1 max-x-movement) (range 1 max-y-movement))]
    (count (filter identity (map (partial angled-tree-square-at? forest position)
                                 movements)))))

(defn all-tree-squares-at
  [forest position]
  (+ (tree-squares-at forest position)
     (angled-tree-squares-at forest position)))

(defn solve-part-two
  "A lazy brute-force check for all possible rotated tree squares."
  [forest]
  (util/collect-imaginary-grid (:width forest)
                               (:height forest)
                               (fn [sum position]
                                 (if (get-in forest position)
                                   (+ sum (all-tree-squares-at forest position))
                                   sum))
                               0))
