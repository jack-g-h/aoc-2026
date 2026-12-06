(ns day-solutions.day-six
  (:require [util]
            [clojure.set :as set]))

(defn instruction-line->lights
  [instruction-line]
  (let [light-ids (mapv #(Integer/parseInt %)
                        (re-seq #"[\d]+" instruction-line))
        main-light (first light-ids)
        other-lights (set (rest light-ids))]
    (reduce into
            {main-light other-lights}
            (map #(hash-map %
                            (set (list main-light)))
                 other-lights))))

(defn parse-instructions
  [instruction-lines]
  (reduce (partial merge-with into)
          (map instruction-line->lights instruction-lines)))

(defn sum-shortest-paths
  "Calculates the sum of the shortest paths from the specified light to every other light in the given grid."
  [grid-description source]
  (loop [sum-of-paths 0
         path-length 1
         targets (set/difference (set (keys grid-description))
                                 (set (list source)))
         working-set (set (list source))]
    (if (empty? working-set)
      sum-of-paths
      (let [next-working-set (set/intersection (reduce into
                                                       (map #(get grid-description %)
                                                            working-set))
                                               targets)]
        (recur (+ sum-of-paths (* path-length (count next-working-set)))
               (inc path-length)
               (set/difference targets next-working-set)
               next-working-set)))))

(defn solve-part-one
  [grid-description]
  (let [centrality-pairs (map (fn [light]
                                [(sum-shortest-paths grid-description light)
                                 light])
                              (keys grid-description))]
    (second (first (sort-by first centrality-pairs)))))
