(ns aoc.core)

(defn foo
  "I don't do a whole lot."
  [x]
  (println x "Hello, World!"))

(defn puzzle [year day part & [test]]
  (let [puzzle-ns (symbol (str "aoc." year ".puzzles.day" day))
        puzzle-fn (symbol (str "part" part))]
    (require puzzle-ns)
    ((ns-resolve puzzle-ns puzzle-fn) year day (when test test))))
