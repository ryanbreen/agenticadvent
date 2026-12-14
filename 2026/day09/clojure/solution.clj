(ns solution
  (:require [clojure.string :as str]))

;; A cell holds a bitmask of the shapes it may still take. Bits 0-5 are the
;; shapes in `shape-chars`; bit 6 marks an obstruction.
(def ^:private shape-chars "|-F7LJ")
(def ^:private base-time [2 3 5 7 11 13])
(def ^:private obstruction 64)
(def ^:private any-shape 63)

;; Directions as bits, in the order used by `neighbours`.
(def ^:private dirs [1 2 4 8]) ; up, right, down, left

(defn- opposite ^long [^long d]
  (bit-or (bit-shift-left (bit-and d 3) 2) (bit-shift-right d 2)))

(def ^:private shape-dirs [5 10 6 12 3 9])

(defn- shapes-in [mask]
  (filter #(bit-test mask %) (range 6)))

;; Per mask: directions some shape may use, and directions every shape uses.
(def ^:private reach
  (vec (for [m (range 128)]
         (if (bit-test m 6) 0 (reduce bit-or 0 (map shape-dirs (shapes-in m)))))))

(def ^:private forced
  (vec (for [m (range 128)]
         (if (bit-test m 6) 0 (reduce bit-and 15 (map shape-dirs (shapes-in m)))))))

(defn- parse [lines]
  (let [cell {\# obstruction \. any-shape}]
    (vec (for [line lines, ch line]
           (or (cell ch) (bit-shift-left 1 (str/index-of shape-chars ch)))))))

(defn- neighbours
  "For each cell, the index of its neighbour in each of `dirs`, or -1 off-grid."
  [w h]
  (vec (for [r (range h), c (range w)]
         [(if (pos? r) (- (+ (* r w) c) w) -1)
          (if (< (inc c) w) (inc (+ (* r w) c)) -1)
          (if (< (inc r) h) (+ (* r w) c w) -1)
          (if (pos? c) (dec (+ (* r w) c)) -1)])))

(defn- mask-at [grid i] (if (neg? i) obstruction (grid i)))

(defn- allowed?
  "Can shape s be used at a cell whose neighbours are nbrs, given the grid?"
  [grid nbrs s]
  (let [sd (shape-dirs s)]
    (every? (fn [[d n]]
              (let [back (opposite d)
                    nm (mask-at grid n)]
                (if (zero? (bit-and sd d))
                  (zero? (bit-and (forced nm) back))
                  (pos? (bit-and (reach nm) back)))))
            (map vector dirs nbrs))))

(defn- propagate
  "Narrow every cell to the shapes consistent with its neighbours until nothing
  changes. Returns nil on a contradiction."
  [grid nbrs]
  (loop [grid grid
         todo (into () (filter #(not= obstruction (grid %))) (range (count grid)))]
    (if-let [i (first todo)]
      (let [m (grid i)
            m' (reduce #(bit-set %1 %2) 0
                       (filter #(allowed? grid (nbrs i) %) (shapes-in m)))]
        (cond
          (= m m') (recur grid (rest todo))
          (zero? m') nil
          :else (recur (assoc grid i m')
                       (into (rest todo)
                             (remove #(or (neg? %) (= obstruction (grid %))))
                             (nbrs i)))))
      grid)))

(defn- print-time [w grid]
  (reduce + (for [[i m] (map-indexed vector grid)
                  :when (and (pos? m) (< m obstruction) (zero? (bit-and m (dec m))))]
              (* (base-time (Long/numberOfTrailingZeros m))
                 (+ 1 (quot i w) (* 1000 (rem i w)))))))

(defn- circuits
  "Joins cells along the connections already certain. Returns the number of
  closed circuits found and, per cell, the root of its chain."
  [grid nbrs]
  (let [parent (int-array (range (count grid)))
        find-root (fn [i]
                    (loop [i i]
                      (let [p (aget parent i)]
                        (if (= p i)
                          i
                          (do (aset parent i (aget parent p))
                              (recur p))))))
        closed (reduce (fn [n i]
                         (reduce (fn [n k]
                                   (if (pos? (bit-and (forced (grid i)) (dirs k)))
                                     (let [ri (find-root i), rj (find-root (nth (nbrs i) k))]
                                       (if (= ri rj)
                                         (inc n)
                                         (do (aset parent ri rj) n)))
                                     n))
                                 n
                                 [1 2]))
                       0
                       (range (count grid)))]
    [closed (mapv find-root (range (count grid)))]))

(defn- without-direction
  "Mask m minus the shapes that connect in direction d."
  [m d]
  (reduce #(if (pos? (bit-and (shape-dirs %2) d)) (bit-clear %1 %2) %1) m (shapes-in m)))

(defn- ban-premature-closures
  "Rules out any connection that would join the two ends of a chain that does
  not yet cover every trace."
  [grid nbrs roots]
  (let [tracks (count (remove #(= obstruction %) grid))
        sizes (frequencies roots)]
    (reduce (fn [grid i]
              (reduce (fn [grid k]
                        (let [j (nth (nbrs i) k), d (dirs k)]
                          (if (and (not (neg? j))
                                   (= (roots i) (roots j))
                                   (< (sizes (roots i)) tracks)
                                   (pos? (bit-and (reach (grid i)) d))
                                   (zero? (bit-and (forced (grid i)) d)))
                            (-> grid
                                (update i without-direction d)
                                (update j without-direction (opposite d)))
                            grid)))
                      grid
                      [1 2]))
            grid
            (range (count grid)))))

(defn- fewest-options
  "Index of the undecided cell with the fewest candidate shapes, or nil."
  [grid]
  (let [undecided (filter #(> (Long/bitCount (grid %)) 1) (range (count grid)))]
    (when (seq undecided)
      (apply min-key #(Long/bitCount (grid %)) undecided))))

(defn- settle
  "Propagate and ban premature closures until nothing changes. Returns the
  settled grid and its closed-circuit count, or nil on a contradiction."
  [grid nbrs]
  (when-let [grid (propagate grid nbrs)]
    (let [[closed roots] (circuits grid nbrs)
          banned (when (zero? closed) (ban-premature-closures grid nbrs roots))]
      (if (or (nil? banned) (= banned grid))
        [grid closed]
        (recur banned nbrs)))))

(defn- solve-loop
  "Depth-first search over the undecided cells; returns the first fully
  decided grid that forms a single loop."
  [grid nbrs]
  (when-let [[grid closed] (settle grid nbrs)]
    (let [i (fewest-options grid)]
      (cond
        (nil? i) (when (= closed 1) grid)
        (pos? closed) nil
        :else (some #(solve-loop (assoc grid i (bit-shift-left 1 %)) nbrs)
                    (shapes-in (grid i)))))))

(defn -main []
  (let [lines (str/split-lines (str/trim (slurp "../input.txt")))
        w (count (first lines))
        nbrs (neighbours w (count lines))
        deduced (propagate (parse lines) nbrs)]
    (println "Part 1:" (print-time w deduced))
    (println "Part 2:" (print-time w (solve-loop deduced nbrs)))))

(-main)
