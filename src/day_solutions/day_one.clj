(ns day-solutions.day-one
  (:require [util]))

(defn parse-ids
  [input-file]
  (let [lines (util/file-lines-by-day "one" input-file)]
    (mapv #(Integer/parseInt %) lines)))

(defn most-n-ids
  "Sorts the provided id counts by the provided comparator, then returns
   the top n results."
  [id-counts comp n]
  (let [by-count (into (sorted-map-by (fn [key1 key2]
                                        (comp (get id-counts key1)
                                              (get id-counts key2))))
                       id-counts)]
    (take n (keys by-count))))

(defn solve-part-one
  [ids]
  (reduce * (most-n-ids (frequencies ids)
                        >= 3)))

(defn solve-part-two
  [ids]
  (reduce * (most-n-ids (frequencies ids)
                        <= 3)))
