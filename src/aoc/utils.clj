(ns aoc.utils
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defn get-input [year day & [test]]
  (-> (slurp (io/resource (str year "/day" day (when test "_test"))))
      (str/split #"\n")))

(defn get-table-input [year day & [test]]
  (->> (-> (slurp (io/resource (str year "/day" day (when test "_test"))))
           (clojure.string/split #"\n"))
       (mapv #(clojure.string/split % #"\r"))))

(defn get-map-input [year day & [test]]
  (->> (-> (slurp (io/resource (str year "/day" day (when test "_test"))))
           (clojure.string/split #"\n"))
       (mapv
         #(->> (clojure.string/split % #"\r")
               (mapv (fn [r] (map (fn [v] v) (clojure.string/split r #""))))
               flatten))))

(defn get-map-like-input [year day & [test]]
  (->> (-> (slurp (io/resource (str year "/day" day (when test "_test"))))
           (clojure.string/split #"\n"))
       (mapv
         #(->> (clojure.string/split % #"\r")
               (mapv (fn [r] (map (fn [v] (Integer/parseInt v)) (clojure.string/split r #""))))
               flatten))))

(defn from [input row column]
  (try
    (-> (nth input row)
        first
        (clojure.string/split #"")
        (nth column))
    (catch Exception e
      nil)))

(defn find-all [max-columns max-row row column input target coords]
  (if (and (= row max-row) (= column max-columns))
    (if (= target (reduce nth input [row column])) (conj coords [row column]) coords)
    (if (= column max-columns)
      (recur max-columns max-row (inc row) 0 input target (if (= target (reduce nth input [row column])) (conj coords [row column]) coords))
      (recur max-columns max-row row (inc column) input target (if (= target (reduce nth input [row column])) (conj coords [row column]) coords)))))

(defn search [input target]
  (find-all (dec (count (first input))) (dec (count input)) 0 0 input target []))

(defn urdl [[row column]]
  [[(dec row) column]
   [row (inc column)]
   [(inc row) column]
   [row (dec column)]])

(defn all-adjacents [[row column]]
  [[(dec row) (dec column)]
   [(dec row) column]
   [(dec row) (inc column)]
   [row (dec column)]
   [row (inc column)]
   [(inc row) (dec column)]
   [(inc row) column]
   [(inc row) (inc column)]])

(defn urdl-values-w-coords [[_ row column] input]
  (let [max-row (count input)
        max-column (count (first input))]
    (->> (urdl [row column])
         (mapv (fn [[r c]] (if (and (>= r 0) (>= c 0) (< r max-row) (< c max-column)) [(reduce nth input [r c]) r c])))
         (remove nil?))))

(defn outside? [[row column] max-rows max-columns]
  (if (or (or (< row 0) (> row max-rows))
          (or (< column 0) (> column max-columns)))
    true
    false))
