(ns solution
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def input-file
  (io/file (or (some-> *file* io/file .getAbsoluteFile .getParentFile) (io/file "."))
           ".." "input.txt"))

(defn parse-trees
  "Returns the grid size and a vector of [x y] tree coordinates."
  [text]
  (let [rows (remove str/blank? (str/split-lines text))]
    {:size (count rows)
     :trees (vec (for [[y row] (map-indexed vector rows)
                       [x c] (map-indexed vector row)
                       :when (= c \#)]
                   [x y]))}))

(defn count-squares
  "Counts squares whose corners are all trees. Each square is counted once, via
  its edge vector (a, b) with a > 0 and b >= 0. When axis-only? is true, just
  the grid-aligned squares (b = 0) are considered."
  [{:keys [size trees]} axis-only?]
  (let [grid (boolean-array (* size size))
        tree? (fn [^long x ^long y]
                (and (< -1 x size) (< -1 y size)
                     (aget grid (+ (* y size) x))))]
    (doseq [[x y] trees]
      (aset grid (+ (* y size) x) true))
    (reduce
     (fn [^long total [^long px ^long py]]
       (reduce
        (fn [^long n [^long qx ^long qy]]
          (let [a (- qx px)
                b (- qy py)]
            (if (and (pos? a) (>= b 0) (or (not axis-only?) (zero? b))
                     (tree? (- px b) (+ py a))
                     (tree? (- qx b) (+ qy a)))
              (inc n)
              n)))
        total
        trees))
     0
     trees)))

(defn -main []
  (let [forest (parse-trees (slurp input-file))]
    (println "Part 1:" (count-squares forest true))
    (println "Part 2:" (count-squares forest false))))

(-main)
