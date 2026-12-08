(ns solution
  (:require [clojure.string :as str]))

(defn parse-button [token]
  (let [body (subs token 1 (dec (count token)))]
    (cond
      (= body "oct") (fn [n] (parse-long (Long/toOctalString n)))
      (= body "bksp") (fn [n] (quot n 10))
      (str/includes? body "->") (let [[a b] (str/split body #"->")]
                                  (fn [n] (parse-long (str/replace (str n) a b))))
      (str/starts-with? body "*") (let [k (parse-long (subs body 1))] (fn [n] (* n k)))
      (str/starts-with? body "/") (let [k (parse-long (subs body 1))] (fn [n] (quot n k)))
      :else (fn [n] (parse-long (str n body))))))

(defn parse-input [input]
  (mapv parse-button (str/split (str/trim input) #"\s+")))

(defn step [buttons limit frontier]
  (into #{}
        (comp (mapcat (fn [n] (map #(% n) buttons)))
              (filter #(<= % limit)))
        frontier))

(defn solve-part1 [buttons]
  (->> (iterate #(step buttons Long/MAX_VALUE %) #{0})
       (take 4)
       (reduce into #{})
       (reduce +)))

(defn solve-part2 [buttons]
  (loop [seen #{0}, frontier #{0}]
    (let [fresh (remove seen (step buttons 9999 frontier))]
      (if (empty? fresh)
        (reduce + seen)
        (recur (into seen fresh) (set fresh))))))

(defn -main []
  (let [buttons (parse-input (slurp "../input.txt"))]
    (println "Part 1:" (solve-part1 buttons))
    (println "Part 2:" (solve-part2 buttons))))

(-main)
