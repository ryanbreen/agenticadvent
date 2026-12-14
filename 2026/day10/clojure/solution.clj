(ns solution
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def moves [[-1 0] [1 0] [0 -1] [0 1]])

(defn parse-chambers
  "Split a region into its connected areas. Each holds one robot and one shelter.
  Cells are renumbered 0..n-1; :next[d][cell] is where a move in direction d
  leads (the cell itself when blocked)."
  [region]
  (let [grid (str/split-lines region)
        open? (fn [[r c]] (not= \# (get-in grid [r c] \#)))
        flood (fn [start]
                (loop [seen {start 0}, order [start], i 0]
                  (if (= i (count order))
                    order
                    (let [[r c] (order i)
                          fresh (for [[dr dc] moves
                                      :let [q [(+ r dr) (+ c dc)]]
                                      :when (and (open? q) (not (seen q)))]
                                  q)
                          seen' (reduce #(if (%1 %2) %1 (assoc %1 %2 (count %1))) seen fresh)]
                      (recur seen' (into order (remove seen fresh)) (inc i))))))
        points (for [r (range (count grid)), c (range (count (first grid)))
                     :when (open? [r c])]
                 [r c])]
    (loop [todo points, claimed #{}, chambers []]
      (if-let [start (first (remove claimed todo))]
        (let [cells (flood start)
              index (zipmap cells (range))]
          (recur todo (into claimed cells)
                 (conj chambers
                       {:size    (count cells)
                        :next    (vec (for [[dr dc] moves]
                                        (mapv (fn [[r c :as p]]
                                                (index [(+ r dr) (+ c dc)] (index p)))
                                              cells)))
                        :robot   (index (first (filter #(= \@ (get-in grid %)) cells)))
                        :shelter (index (first (filter #(= \S (get-in grid %)) cells)))})))
        chambers))))

(defn distances-to
  "Distance from every cell of the chamber to target (moves are reversible)."
  [{:keys [size next]} target]
  (loop [dist (assoc (vec (repeat size -1)) target 0), frontier [target]]
    (if (empty? frontier)
      dist
      (let [[dist' frontier'] (reduce (fn [[d fr] [p q]]
                                        (if (neg? (d q)) [(assoc d q (inc (d p))) (conj fr q)] [d fr]))
                                      [dist []]
                                      (for [p frontier, step next] [p (step p)]))]
        (recur dist' frontier')))))

(defn individual-moves
  "Part 1: robots move one at a time, so each walks its own shortest path."
  [chambers]
  (transduce (map #(get (distances-to % (:shelter %)) (:robot %))) + chambers))

(defn broadcast-moves
  "Part 2: every robot gets every instruction. Breadth-first search over the joint
  position, expanding a state only while the farthest robot can still reach its
  shelter in the moves that remain; the budget grows by an eighth until the search succeeds
  (any budget at least the answer yields it exactly)."
  [chambers]
  (let [to-shelter (mapv #(distances-to % (:shelter %)) chambers)
        nexts (mapv :next chambers)
        farthest (fn [state]
                   (reduce-kv (fn [worst i pos] (max worst (get-in to-shelter [i pos]))) 0 state))
        step (fn [state d]
               (reduce-kv (fn [out i pos] (assoc! out i (get-in nexts [i d pos])))
                          (transient state) state))
        start (mapv :robot chambers)]
    (loop [budget (farthest start)]
      (or (loop [steps 0, seen #{start}, frontier [start]]
            (when (and (<= steps budget) (seq frontier))
              (if (some #(zero? (farthest %)) frontier)
                steps
                (let [fresh (distinct (for [s frontier, d (range 4)
                                            :let [q (persistent! (step s d))]
                                            :when (and (<= (farthest q) (- budget steps 1))
                                                       (not (seen q)))]
                                        q))]
                  (recur (inc steps) (into seen fresh) fresh)))))
          (recur (+ budget 1 (quot budget 8)))))))

(defn -main []
  (let [regions (map parse-chambers (str/split (str/trim (slurp (io/file "../input.txt"))) #"\n\n"))
        product (fn [f] (transduce (map f) *' 1 regions))]
    (println "Part 1:" (product individual-moves))
    (println "Part 2:" (product broadcast-moves))))

(-main)
