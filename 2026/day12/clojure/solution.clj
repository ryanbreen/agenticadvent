(ns solution
  (:require [clojure.string :as str])
  (:import (java.util Arrays Comparator PriorityQueue)))

;; Day 12: Unfathomable Workshop
;;
;; The map is far too big to build, so each block of rooms is summarised by its
;; "ports": the doors on its outer edge that connect to another outer door,
;; plus the shortest distance between every pair of them. A block one level up
;; is a grid of such blocks; its summary comes from a Dijkstra over the ports
;; of its sub-blocks. Sides are numbered 0=north 1=south 2=west 3=east, and a
;; port is [side offset-along-side], offsets counted in rooms.

(def ^:const inf (quot Long/MAX_VALUE 4))
(def expansions 8)

(defn parse-rooms
  "Map of room name -> {:rec grid-of-names :mundane grid-of-walls}."
  [text]
  (->> (str/split-lines text)
       (partition-by str/blank?)
       (remove (comp str/blank? first))
       (partition 3)
       (into {} (map (fn [[[header] rec mundane]]
                       [(nth header 6) {:rec (mapv vec rec)
                                        :mundane (mapv vec mundane)}])))))

(defn doors
  "The doorway cell on each side of a mundane room: [[side [row col]] ...]."
  [grid]
  (let [last-ix (dec (count grid))
        open (fn [cells] (first (keep-indexed #(when (= %2 \.) %1) cells)))]
    (->> [[0 [0 (open (first grid))]]
          [1 [last-ix (open (peek grid))]]
          [2 [(open (map first grid)) 0]]
          [3 [(open (map peek grid)) last-ix]]]
         (filter (fn [[_ [r c]]] (and r c))))))

(defn bfs
  "Steps from start to every reachable floor cell of a mundane room."
  [grid start]
  (let [n (count grid)]
    (loop [dist {start 0}, frontier [start], steps 1]
      (if (empty? frontier)
        dist
        (let [fresh (distinct
                     (for [[r c] frontier
                           [dr dc] [[1 0] [-1 0] [0 1] [0 -1]]
                           :let [cell [(+ r dr) (+ c dc)]]
                           :when (and (every? #(< -1 % n) cell)
                                      (= \. (get-in grid cell))
                                      (not (contains? dist cell)))]
                       cell))]
          (recur (into dist (map #(vector % steps)) fresh) fresh (inc steps)))))))

(defn prune
  "Build a table keeping only ports that reach another port. d is a vector of
  long arrays indexed like ports."
  [ports d]
  (let [live (filterv (fn [i] (some #(and (not= i %) (< (aget ^longs (d i) %) inf))
                                    (range (count ports))))
                      (range (count ports)))]
    {:ports (mapv ports live)
     :index (into {} (map-indexed (fn [i p] [(ports p) i])) live)
     :d (mapv (fn [i] (long-array (map #(aget ^longs (d i) %) live))) live)}))

(defn room-table
  "Summary of a single room: its doors and the distances between them."
  [{:keys [mundane]}]
  (let [ds (doors mundane)
        dists (map (fn [[_ cell]] (bfs mundane cell)) ds)]
    (prune (mapv (fn [[side]] [side 0]) ds)
           (mapv (fn [dist] (long-array (map (fn [[_ cell]] (get dist cell inf)) ds)))
                 dists))))

(defn shortest
  "Dijkstra from src over the port graph of an assembled block."
  ^longs [{:keys [^ints block-of ^ints local ^ints cross ^ints bases rows total]} src]
  (let [dist (long-array total inf)
        pq (PriorityQueue. 64 (reify Comparator
                                (compare [_ a b]
                                  (Long/compare (aget ^longs a 0) (aget ^longs b 0)))))
        relax! (fn [v d]
                 (when (< d (aget dist v))
                   (aset dist v d)
                   (.add pq (long-array [d v]))))]
    (aset dist src 0)
    (.add pq (long-array [0 src]))
    (loop []
      (when-let [^longs top (.poll pq)]
        (let [d (aget top 0)
              u (int (aget top 1))]
          (when (= d (aget dist u))
            (let [b (aget block-of u)
                  base (aget bases b)
                  ^longs row (nth (nth rows b) (aget local u))
                  x (aget cross u)]
              (dotimes [j (alength row)]
                (let [w (aget row j)]
                  (when (< w inf) (relax! (+ base j) (+ d w)))))
              (when (>= x 0) (relax! x (inc d)))))
          (recur))))
    dist))

(def steps [[-1 0] [1 0] [0 -1] [0 1]])

(defn assemble
  "Summary of a square grid of sub-block tables, each `span` rooms wide."
  [grid span]
  (let [n (count grid)
        blocks (vec (for [r (range n) c (range n)] [r c (get-in grid [r c])]))
        bases (vec (reductions + 0 (map #(count (:ports (nth % 2))) blocks)))
        block-ix (fn [r c] (+ (* r n) c))
        nodes (vec (for [b (range (count blocks))
                         :let [[r c t] (blocks b)]
                         i (range (count (:ports t)))]
                     [b r c i ((:ports t) i)]))
        cross (int-array
               (for [[_ r c _ [side off]] nodes
                     :let [[dr dc] (steps side)
                           r2 (+ r dr), c2 (+ c dc)
                           t2 (when (and (< -1 r2 n) (< -1 c2 n)) (get-in grid [r2 c2]))
                           j (some-> t2 :index (get [(bit-xor side 1) off]))]]
                 (if j (+ (bases (block-ix r2 c2)) j) -1)))
        graph {:block-of (int-array (map first nodes))
               :local (int-array (map #(nth % 3) nodes))
               :cross cross
               :bases (int-array bases)
               :rows (mapv (comp :d #(nth % 2)) blocks)
               :total (count nodes)}
        outer (vec (keep-indexed
                    (fn [u [_ r c _ [side off]]]
                      (when (case (int side)
                              0 (zero? r), 1 (= r (dec n)), 2 (zero? c), 3 (= c (dec n)))
                        [u [side (+ off (* span (if (< side 2) c r)))]]))
                    nodes))
        d (mapv (fn [[src]]
                  (let [dist (shortest graph src)]
                    (long-array (map (fn [[u]] (aget dist u)) outer))))
                outer)]
    (prune (mapv second outer) d)))

(defn solve-levels
  "Table for every room type, expanded `expansions` times."
  [rooms expansions]
  (let [n (count (:rec (val (first rooms))))]
    (loop [tables (update-vals rooms room-table), span 1, left (inc expansions)]
      (if (zero? left)
        tables
        (recur (update-vals rooms
                            (fn [{:keys [rec]}]
                              (assemble (mapv #(mapv tables %) rec) span)))
               (* span n)
               (dec left))))))

(defn part1 [text]
  (let [{:keys [ports d]} ((solve-levels (parse-rooms text) expansions) \T)
        sides (mapv first ports)]
    (apply min (for [i (range (count ports)), j (range (count ports))
                     :when (and (= 2 (sides i)) (= 3 (sides j)))]
                 (aget ^longs (d i) j)))))

(defn part2 []
  0)

(defn -main []
  (let [text (slurp "../input.txt")]
    (println "Part 1:" (part1 text))
    (println "Part 2:" (part2))))

(-main)
