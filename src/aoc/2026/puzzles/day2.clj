(ns aoc.2026.puzzles.day2
  (:require [clojure.string :as str]))

(def waypoint "roygbvroygbv")

(defn distance [form to]
  (if (= (str form) (str to))
    6
    (let [form-idx (.indexOf waypoint (str form))
          to-idx (.indexOf (subs waypoint form-idx) (str to))]
      to-idx)))

(defn part1 [& [year day test]]
  (let [program (first (aoc.utils/get-input year day (when test test)))]
    (loop
      [travelled 0
       program program
       position "r"]
      (if (empty? program)
        travelled
        (let [next (first program)]
          (recur (+ travelled (distance position next))
                 (rest program)
                 next))))))

(defn arrange [program]
  (let [r (count (re-seq #"r" program))
        o (count (re-seq #"o" program))
        y (count (re-seq #"y" program))
        g (count (re-seq #"g" program))
        b (count (re-seq #"b" program))
        v (count (re-seq #"v" program))]
  (str/join "" (concat (repeat r "r") (repeat v "v") (repeat b "b") (repeat g "g") (repeat y "y") (repeat o "o")))))

(defn part2 [& [year day test]]
  (let [program (first (aoc.utils/get-input year day (when test test)))
        re-arranged-program (arrange program)]
    (loop
      [travelled 0
       program re-arranged-program
       position "r"]
      (if (empty? program)
        travelled
        (let [next (first program)]
          (recur (+ travelled (distance position next))
                 (rest program)
                 next))))))
