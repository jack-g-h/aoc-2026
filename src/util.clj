(ns util)

(defn file-lines-by-day
  [day input-file]
  (let [filepath (str "resources/day_inputs/day_" day "/" input-file)]
    (with-open [file (clojure.java.io/reader filepath)]
      (doall (line-seq file)))))