(ns solution
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defn consistent?
  "True when repeating a pattern of length p can match every known color."
  [^String barcode p]
  (let [slots (char-array p \?)]
    (loop [i 0]
      (if (= i (.length barcode))
        true
        (let [c (.charAt barcode i)
              k (rem i p)
              s (aget slots k)]
          (cond
            (= c \?) (recur (inc i))
            (= s \?) (do (aset slots k c) (recur (inc i)))
            (= s c) (recur (inc i))
            :else false))))))

(defn min-instructions
  "Shortest repeating pattern that reproduces the barcode's known colors."
  [^String barcode]
  (->> (range 1 (inc (max 1 (.length barcode))))
       (some #(when (consistent? barcode %) %))))

(defn -main []
  (let [lines (->> (io/file "../input.txt") slurp str/split-lines (remove str/blank?))]
    (println "Part 1:" (transduce (map min-instructions) + lines))
    (println "Part 2:" (min-instructions (apply str lines)))))

(-main)
