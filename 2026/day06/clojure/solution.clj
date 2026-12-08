(ns solution
  (:require [clojure.string :as str]))

(defn parse-input
  "Parse lines like \"5-7,6,2\" into an undirected adjacency map {id #{ids}}."
  [text]
  (let [edges (for [line (str/split-lines text)
                    :when (not (str/blank? line))
                    :let [[from tos] (str/split line #"-")]
                    to (str/split tos #",")]
                [(parse-long from) (parse-long to)])]
    (reduce (fn [g [a b]]
              (-> g
                  (update a (fnil conj #{}) b)
                  (update b (fnil conj #{}) a)))
            {}
            edges)))

(defn distances
  "Breadth-first distances from start to every node."
  [graph start]
  (loop [dist {start 0}
         frontier [start]]
    (if (empty? frontier)
      dist
      (let [step (inc (dist (first frontier)))
            fresh (into #{} (comp (mapcat graph) (remove dist)) frontier)]
        (recur (into dist (map #(vector % step)) fresh)
               (vec fresh))))))

(defn farthest [dist]
  (key (apply max-key val dist)))

(defn corners
  "Two opposite corners a, b and a third corner c, found by double sweep."
  [graph]
  (let [a (farthest (distances graph (first (keys graph))))
        b (farthest (distances graph a))
        c (first (filter #(and (= 2 (count (graph %))) (not= % a) (not= % b)) (keys graph)))]
    [a b c]))

(defn local-coords
  "Unfold the grid into coordinates relative to corner a, as {id [x y]}."
  [graph]
  (let [[a b c] (corners graph)
        da (distances graph a)
        db (distances graph b)
        dc (distances graph c)
        side (quot (da b) 2)]
    (into {}
          (for [[id d] da
                :let [x (quot (+ d (dc id) (- side)) 2)]]
            [id [x (- d x)]]))))

(defn solve-part1 [graph]
  (let [local (local-coords graph)
        middle (quot (apply max (map first (vals local))) 2)]
    (some (fn [[id xy]] (when (= xy [middle middle]) id)) local)))

(def transforms
  "The eight rotations and reflections of the plane."
  (for [swap [false true] sx [1 -1] sy [1 -1]]
    (fn [[x y]] (let [[x y] (if swap [y x] [x y])] [(* sx x) (* sy y)]))))

(defn solve-part2 [graph]
  (let [local (local-coords graph)
        targets {1 [47 30] 2 [29 59] 3 [56 35]}
        place (fn [t id [dx dy]]
                (let [[x y] (t (local id))] [(+ x dx) (+ y dy)]))]
    (some (fn [t]
            (let [[x1 y1] (t (local 1))
                  [tx ty] (targets 1)
                  offset [(- tx x1) (- ty y1)]]
              (when (every? (fn [[id target]] (= target (place t id offset))) targets)
                (str/join "," (place t 2026 offset)))))
          transforms)))

(defn -main []
  (let [graph (parse-input (slurp "../input.txt"))]
    (println "Part 1:" (solve-part1 graph))
    (println "Part 2:" (solve-part2 graph))))

(-main)
