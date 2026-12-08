(ns solution
  (:require [clojure.string :as str]))

;; Each instruction is a linear equation over the unknown locations. An
;; expression is {:vars {name coefficient}, :c [x y]} meaning
;; sum(coefficient * location) + c. Equations are solved by Gaussian
;; elimination with exact rational arithmetic, so a location can be deduced
;; even when the instructions only pin it down indirectly.

(defn- num-of [s] (parse-long (str/replace s "+" "")))

(defn parse-line [line]
  (if-let [[_ n x y] (re-matches #"(\w+) is at (-?\d+),(-?\d+)" line)]
    {:vars {n 1} :c [(- (num-of x)) (- (num-of y))]}
    (if-let [[_ n dx dy from] (re-matches #"(\w+) is ([-+]?\d+),([-+]?\d+) from (\w+)" line)]
      {:vars (merge-with + {n 1} {from -1}) :c [(- (num-of dx)) (- (num-of dy))]}
      (when-let [[_ n a b] (re-matches #"(\w+) is between (\w+) and (\w+)" line)]
        {:vars (merge-with + {n 2} (merge-with + {a -1} {b -1})) :c [0 0]}))))

(defn scale [k {:keys [vars c]}]
  {:vars (update-vals vars #(* k %)) :c (mapv #(* k %) c)})

(defn add [e1 e2]
  {:vars (->> (merge-with + (:vars e1) (:vars e2)) (remove (comp zero? val)) (into {}))
   :c (mapv + (:c e1) (:c e2))})

(defn substitute
  "Replaces every solved variable in expr until only free variables remain."
  [solved expr]
  (if-let [[v k] (first (filter (comp solved key) (:vars expr)))]
    (recur solved (add (update expr :vars dissoc v) (scale k (solved v))))
    expr))

(defn eliminate [solved equation]
  (let [{:keys [vars c]} (substitute solved equation)]
    (if-let [[v k] (first vars)]
      (assoc solved v (scale (/ -1 k) {:vars (dissoc vars v) :c c}))
      solved)))

(defn locate [solved name]
  (let [{:keys [vars c]} (substitute solved {:vars {name 1} :c [0 0]})]
    (when (empty? vars) c)))

(defn fmt [[x y]] (str x "," y))

(defn -main []
  (let [equations (->> (slurp "../input.txt") str/split-lines (keep parse-line))
        solved (reduce eliminate {} equations)]
    (println "Part 1:" (fmt (locate solved "SHOVEL")))
    (println "Part 2:" (fmt (locate solved "X")))))

(-main)
