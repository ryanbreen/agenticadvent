(ns solution
  (:require [clojure.string :as str]))

(def part2-offset 100000000000000)

(defn parse-input [text]
  (let [[seed start len] (map #(second (str/split % #": ")) (str/split-lines text))]
    {:seed seed
     :start (parse-long start)
     :len (parse-long len)}))

(defn length-after
  "Length of the string once `n` extension steps have been applied."
  [seed-len n]
  (+ seed-len (quot (* n (inc n)) 2)))

(defn step-containing
  "Smallest step n whose result is longer than 0-based index p."
  [seed-len p]
  (loop [n (long (Math/sqrt (* 2.0 p)))]
    (cond
      (<= (length-after seed-len n) p) (recur (inc n))
      (and (pos? n) (> (length-after seed-len (dec n)) p)) (recur (dec n))
      :else n)))

(defn source-index
  "Trace the 0-based index p back through the extension steps to a seed index."
  [seed-len p]
  (loop [p p]
    (if (< p seed-len)
      p
      (let [n (step-containing seed-len p)
            offset (- p (length-after seed-len (dec n)))]
        ;; Step n copies the n letters at indices n-1 .. 2n-2 in reverse order.
        (recur (- (* 2 (dec n)) offset))))))

(defn password [{:keys [seed start len]}]
  (let [seed-len (count seed)]
    (apply str (for [i (range len)]
                 (nth seed (source-index seed-len (+ (dec start) i)))))))

(defn -main []
  (let [{:keys [start] :as params} (parse-input (slurp "../input.txt"))]
    (println "Part 1:" (password params))
    (println "Part 2:" (password (assoc params :start (+ start part2-offset))))))

(-main)
