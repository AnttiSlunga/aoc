(ns aoc.2026.puzzles.day4
  (:require [clojure.string :as str]))

(defn shortest-question-run [s]
  (let [runs (re-seq #"(?<=[^?])\?+(?=[^?])" s)]
    (when (seq runs)
      (apply min (map count runs)))))

(defn no-repeating-pattern? [s]
  (not (let [n (count s)]
         (boolean
           (some (fn [k]
                   (every? (fn [i] (= (nth s i) (nth s (mod i k))))
                           (range n)))
                 (range 1 n))))))

(defn find-pattern [s min-len letters]
  (let [n (count s)
        allowed (set letters)]
    (some
      (fn [k]
        (loop [i 0
               slots (vec (repeat k nil))]
          (if (= i n)
            (apply str (map #(or % (first letters)) slots))
            (let [c (nth s i)]
              (cond
                (= c \?) (recur (inc i) slots)
                (not (allowed c)) nil
                :else
                (let [slot (mod i k)
                      cur (nth slots slot)]
                  (cond
                    (nil? cur) (recur (inc i) (assoc slots slot c))
                    (= cur c) (recur (inc i) slots)
                    :else nil)))))))
      (range min-len (inc n)))))

(defn handle-row [row]
  (if (or (every? #(= \? %) row) (= 1 (count (frequencies (remove #(= \? %) row)))))
    1
    (if (and (not (str/includes? row "?")) (no-repeating-pattern? row))
      (count row)
      (let [row-lenght (count row)
            question-run (shortest-question-run row)
            sequence-size (count (remove #(= \? %) (distinct (take row-lenght row))))
            letters (apply str (remove #(= \? %) (distinct (take (count row) row))))
            highest-frequency (apply max (vals (frequencies (remove #(= \? %) row))))
            pattern (find-pattern row sequence-size letters)
            _ (println "row" row "sequence-size" sequence-size " freq  " highest-frequency "pattern" pattern)

            #_#_boost (if (and (some? question-run)
                           (>= highest-frequency sequence-size)
                           (< question-run sequence-size)) highest-frequency 0)
            #_ (println "row" row "sequence-size" sequence-size "question-run" question-run " freq  " highest-frequency
                       "   =>  " sequence-size " + " (if (and (some? question-run)
                                                              (not (= 0 (mod question-run sequence-size))))
                                                       (mod question-run sequence-size)
                                                       0) " + " boost
                       " = "
                       (+ sequence-size
                          (if (and (some? question-run)
                                   (not (= 0 (mod question-run sequence-size))))
                            (mod question-run sequence-size)
                            0)
                          boost))]
        #_(+ sequence-size
           (if (and (some? question-run)
                      (not (= 0 (mod question-run sequence-size))))
             (mod question-run sequence-size)
             0)
           boost)
        (count pattern)))))

;(3 + 2 + 5 + 4 + 1 + 1 + 1 + 1 + 2 + 3 + 7 + 5 + 1) => 36
;9039 8816 too high
;7745 too low
;not 8142
;oli 8073
(defn part1 [& [year day test]]
  (let [rows (aoc.utils/get-input year day (when test test))]
    (loop
      [rows rows
       count 0]
      (if (empty? rows)
        count
        (recur (rest rows) (+ count (handle-row (first rows))))))))

;1861
(defn part2 [& [year day test]]
  (let [rows (aoc.utils/get-input year day (when test test))
        row (apply str rows)
        row-lenght (count row)
        sequence-size (count (remove #(= \? %) (distinct (take row-lenght row))))
        letters (apply str (remove #(= \? %) (distinct (take (count row) row))))]
    (count (find-pattern row sequence-size letters))))
