(ns day-solutions.day-four
  (:require [util]
            [clojure.string :as str]))

(defn matches-instructions?
  "Checks if the given barcode snippet matches against the printer instructions."
  [snippet instructions]
  (every? identity (mapv (fn [color instruction]
                           (or (= \? color)
                               (= color instruction)))
                         snippet instructions)))

(defn generates-barcode?
  "Checks that every instruction-sized section of the barcode (plus the remainder at the end)
   matches against the printer instructions."
  [barcode instructions]
  (loop [remaining barcode]
    (if (and (not-empty remaining)
             (matches-instructions? (take (count instructions) remaining)
                                    instructions))
      (recur (drop (count instructions) remaining))
      (empty? remaining))))

(defn realize-first-unknown
  "Returns a collection of all possible substitutions of the first `?` character of the provided instruction string."
  [instruction-base]
  (map (partial str/replace-first instruction-base "?") "roygbv"))

(defn instruction-collection
  "Takes a string of colors and `?`, returning a collection of all possible instructions filling in those `?`."
  [instruction-base]
  (let [unknowns (count (filterv (partial = \?) instruction-base))]
    (loop [to-realize unknowns
           instruction-strings (list instruction-base)]
      (if (= to-realize 0)
        instruction-strings
        (recur (dec to-realize)
               (mapcat realize-first-unknown instruction-strings))))))

(defn generated-by-instruction-of-length?
  "Brute-force tests all possible instructions of the given length."
  [barcode length]
  (if (>= length (count barcode))
    true
    (let [instruction-base (apply str (take length barcode))
          instruction-strings (instruction-collection instruction-base)]
      (some (partial generates-barcode? barcode)
            instruction-strings))))

(defn shortest-generator
  "Brute force to find the shortest possible generator length."
  [barcode]
  (loop [instruction-length 1]
    (if (generated-by-instruction-of-length? barcode instruction-length)
      instruction-length
      (recur (inc instruction-length)))))

(defn solve-part-one
  [barcodes]
  (reduce + (map shortest-generator barcodes)))
