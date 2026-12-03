(ns util)

(defn file-lines-by-day
  [day input-file]
  (let [filepath (str "resources/day_inputs/day_" day "/" input-file)]
    (with-open [file (clojure.java.io/reader filepath)]
      (doall (line-seq file)))))

(defn collect-imaginary-grid
  "Walks across an imaginary grid of the provided dimensions, passing the current position
   to an accumulator function at all valid cells."
  [width height process-cell initial]
  (loop [x-pos 0
         y-pos 0
         cumulative initial]
    (cond
      (> x-pos width) (recur 0 (inc y-pos) cumulative)
      (> y-pos height) cumulative
      :else (recur (inc x-pos) y-pos
                   (process-cell cumulative [x-pos y-pos])))))

(defn collect-literal-grid
  "Walks across an imaginary grid of the provided dimensions, passing the current position and
   value to an accumulator function at all valid cells. Requires that the grid be represented by
   a two-dimensional collection."
  [grid width height process-cell initial]
  (loop [x-pos 0
         y-pos 0
         cumulative initial]
    (cond
      (> x-pos width) (recur 0 (inc y-pos) cumulative)
      (> y-pos height) cumulative
      :else (recur (inc x-pos) y-pos
                   (process-cell cumulative [x-pos y-pos] (get-in grid [y-pos x-pos]))))))
