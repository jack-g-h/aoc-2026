(ns day-solutions.day-five
  (:require [util]
            [clojure.math :as math]
            [clojure.string :as string]))

(defn make-digit-appender
  [digit]
  (fn [number]
    (+ (* 10 number) digit)))

(defn make-digit-multiplier
  [digit]
  (fn [number]
    (* number digit)))

(defn make-digit-divider
  [digit]
  (fn [number]
    (util/floor-quot number digit)))

(defn integer->coll
  "Turns an integer into a collection of its digits."
  [integer]
  (let [remainder (util/floor-quot integer 10)]
    (if (> remainder 0)
      (conj (integer->coll remainder)
            (mod integer 10))
      [(mod integer 10)])))

(defn coll->integer
  "Turns a collection of digits into an integer."
  [digits]
  (reduce (fn [running digit]
            (+ (* 10 running) digit))
          digits))

(defn make-digit-swapper
  [swap-from swap-to]
  (fn [number]
    (coll->integer (replace {swap-from swap-to}
                            (integer->coll number)))))

(defn decimal->octal
  [number]
  (read-string (Integer/toOctalString number)))

(defn remove-least-significant-digit
  [number]
  (util/floor-quot number 10))

(defn button-str->button-fn
  [button-string]
  (cond
    (= button-string "[oct]")
    decimal->octal

    (= button-string "[bksp]")
    remove-least-significant-digit

    (string/includes? button-string ">")
    (let [digits (map #(Integer/parseInt %) (re-seq #"\d" button-string))]
      (make-digit-swapper (first digits) (second digits)))

    :else
    (let [digit (Integer/parseInt (re-find #"\d" button-string))]
      (cond
        (string/includes? button-string "*")
        (make-digit-multiplier digit)

        (string/includes? button-string "/")
        (make-digit-divider digit)

        :else
        (make-digit-appender digit)))))

(defn parse-microwave-panel
  [button-line]
  (let [buttons (string/split (first button-line) #" ")]
    (map button-str->button-fn buttons)))

(defn attempt-all-buttons
  [button-functions values]
  (mapcat (fn [value]
            (mapv #(% value)
                  button-functions))
          values))

(defn solve-part-one
  [button-functions]
  (loop [iterations 0
         values (set (list 0))]
    (if (>= iterations 3)
      (reduce + values)
      (recur (inc iterations)
             (into values
                   (attempt-all-buttons button-functions values))))))

(defn filter-by-digits
  [max-digits values]
  (filterv #(> (math/pow 10 max-digits) %) values))

(defn solve-part-two
  [button-functions]
  (loop [values (set (list 0))
         working-set (set (list 0))]
    (let [produced-values (->> working-set
                               (attempt-all-buttons button-functions)
                               (filter-by-digits 4)
                               (into (set '())))
          known-values (into values working-set)
          new-values (clojure.set/difference produced-values
                                             known-values)]
      (if (empty? new-values)
        (reduce + values)
        (recur (into known-values new-values)
               new-values)))))
