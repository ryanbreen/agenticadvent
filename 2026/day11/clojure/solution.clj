(ns solution
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def item 2026)

(defn parse-line
  "Parse one instruction into {:op :add|:sub, :x n, :cmp :lt|:gt|nil, :y n}."
  [line]
  (let [[_ add sub c y] (re-matches #"acc = (?:acc \+ (-?\d+)|(-?\d+) - acc)(?: if acc ([<>]) (-?\d+))?" line)]
    {:op  (if add :add :sub)
     :x   (parse-long (or add sub))
     :cmp (case c "<" :lt ">" :gt nil)
     :y   (some-> y parse-long)}))

(defn parse-input [text]
  (->> (str/split-lines text)
       (remove str/blank?)
       (mapv parse-line)))

(defn applies? [{:keys [cmp y]} acc]
  (case cmp
    :lt (< acc y)
    :gt (> acc y)
    true))

(defn run-forward [program acc]
  (reduce (fn [acc {:keys [op x] :as ins}]
            (if (applies? ins acc)
              (if (= op :add) (+ acc x) (- x acc))
              acc))
          acc program))

;; Sets of integers are sorted vectors of disjoint, non-adjacent [lo hi] intervals.

(defn normalize [intervals]
  (reduce (fn [acc [lo hi :as iv]]
            (let [[plo phi] (peek acc)]
              (if (and plo (<= lo (inc phi)))
                (conj (pop acc) [plo (max phi hi)])
                (conj acc iv))))
          [] (sort-by first intervals)))

(defn clip
  "Intersect with the range [lo, hi]."
  [intervals lo hi]
  (into [] (keep (fn [[a b]]
                   (let [a (max a lo) b (min b hi)]
                     (when (<= a b) [a b]))))
        intervals))

(defn preimage-map
  "Image of the set under the inverse of the instruction's arithmetic."
  [intervals {:keys [op x]}]
  (if (= op :add)
    (mapv (fn [[a b]] [(- a x) (- b x)]) intervals)
    (mapv (fn [[a b]] [(- x b) (- x a)]) (rseq intervals))))

(defn step-back [intervals {:keys [cmp y] :as ins}]
  (let [mapped (preimage-map intervals ins)
        min-v Long/MIN_VALUE
        max-v Long/MAX_VALUE]
    (case cmp
      nil mapped
      :lt (normalize (into (clip mapped min-v (dec y)) (clip intervals y max-v)))
      :gt (normalize (into (clip mapped (inc y) max-v) (clip intervals min-v y))))))

(defn count-preimages [program target]
  (->> (reduce step-back [[target target]] (rseq program))
       (transduce (map (fn [[a b]] (inc (- b a)))) +)))

(defn -main []
  (let [dir     (.getParentFile (.getCanonicalFile (io/file *file*)))
        program (parse-input (slurp (io/file dir ".." "input.txt")))]
    (println "Part 1:" (run-forward program item))
    (println "Part 2:" (count-preimages program item))))

(-main)
