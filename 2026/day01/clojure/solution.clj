(ns solution
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defn read-ids [path]
  (->> (str/split-lines (slurp path))
       (remove str/blank?)
       (mapv parse-long)))

(defn product-of-extremes
  "Multiplies the IDs of the first three entries of `frequencies` ordered by `cmp` on count."
  [freqs cmp]
  (->> (sort-by val cmp freqs)
       (take 3)
       (transduce (map key) * 1)))

(defn -main []
  (let [dir (.getParentFile (.getAbsoluteFile (io/file *file*)))
        freqs (frequencies (read-ids (io/file dir ".." "input.txt")))]
    (println "Part 1:" (product-of-extremes freqs >))
    (println "Part 2:" (product-of-extremes freqs <))))

(-main)
