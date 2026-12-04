(ns day-solutions.day-four
  (:require [util]
            [clojure.string :as str]))

(defn matches-instructions?
  "Checks if the given barcode snippet matches against the provided proto-instruction."
  [proto-instruction snippet]
  (every? identity (mapv (fn [instruction color]
                           (or (= \? color)
                               (= \? instruction)
                               (= color instruction)))
                         proto-instruction snippet)))

(defn substitute-instructions
  "Takes a proto-instruction, and replaces all `?` that align with a non-`?` in the corresponding
   barcode snippet with the latter character."
  [proto-instruction snippet]
  (apply str (map (fn [instruction color]
                    (if (and (= instruction \?)
                             (not= color \?))
                      color
                      instruction))
                  proto-instruction
                  snippet)))

(defn generated-by-instruction-of-length?
  "Checks if an instruction of the specified length can generate the barcode. Lazily restricts the `?` present
   in the instruction."
  [barcode length]
  (if (>= length (count barcode))
    true
    (let [instruction-base (apply str (take length barcode))]
      (loop [proto-instruction instruction-base
             snippets (partition length barcode)]
        (cond
          (empty? snippets)
          true

          (matches-instructions? proto-instruction (first snippets))
          (recur (substitute-instructions proto-instruction (first snippets))
                 (rest snippets))

          :else
          nil)))))c

(defn shortest-generator
  [barcode]
  (loop [instruction-length 1]
    (if (generated-by-instruction-of-length? barcode instruction-length)
      instruction-length
      (recur (inc instruction-length)))))

(defn solve-part-one
  [barcodes]
  (reduce + (map shortest-generator barcodes)))

(defn solve-part-two
  [split-barcode]
  (shortest-generator (apply str split-barcode)))
