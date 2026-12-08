(ns solution
  (:require [clojure.string :as str]))

(def colors "roygbv")

(defn distance
  "Steps from waypoint `from` to the next waypoint of color `to` (1-6)."
  ^long [^long from ^long to]
  (inc (mod (dec (- to from)) 6)))

(defn parse-program [text]
  (mapv #(long (str/index-of colors %)) (str/trim text)))

(defn part1 [program]
  (:total
   (reduce (fn [{:keys [pos total]} color]
             {:pos color :total (+ total (distance pos color))})
           {:pos 0 :total 0}
           program)))

(defn part2
  "Greedy: always take the available color that moves the robot furthest."
  [program]
  (let [freq (frequencies program)
        counts (mapv #(get freq % 0) (range 6))]
    (loop [pos 0, counts counts, total 0]
      (let [color (apply max-key #(if (pos? (counts %)) (distance pos %) -1) (range 6))]
        (if (zero? (counts color))
          total
          (recur color (update counts color dec) (+ total (distance pos color))))))))

(defn -main []
  (let [program (parse-program (slurp "../input.txt"))]
    (println "Part 1:" (part1 program))
    (println "Part 2:" (part2 program))))

(-main)
