(ns day-solutions.day-one
  (:require [util]))

(defn parse-ids
  [input-file]
  (let [lines (util/file-lines-by-day "one" input-file)]
    (mapv #(Integer/parseInt %) lines)))

(defn id-counts
  [ids]
  (letfn [(count-id [id-counts id]
            (if (get id-counts id)
              (update id-counts id inc)
              (assoc id-counts id 1)))]
    (reduce count-id {} ids)))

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
  [input-file]
  (reduce * (most-n-ids (id-counts (parse-ids input-file))
                        >= 3)))

(defn solve-part-two
  [input-file]
  (reduce * (most-n-ids (id-counts (parse-ids input-file))
                        <= 3)))
