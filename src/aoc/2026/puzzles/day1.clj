(ns aoc.2026.puzzles.day1
  (:require [aoc.utils :as utils]
            [clojure.string :as str]))

(defn part1 [& [year day test]]
  (println "Part 1 of" year "day" day)
  (->> (mapv Integer/parseInt (utils/get-input year day (when test test)))
       (sort <)
       frequencies
       (sort-by second)
       (take-last 3)
       (map first)
       (apply *)))

(defn part2 [& [year day test]]
  (println "Part 2")
  (->> (mapv Integer/parseInt (utils/get-input year day (when test test)))
       (sort <)
       frequencies
       (sort-by second)
       (take 3)
       (map first)
       (apply *)))