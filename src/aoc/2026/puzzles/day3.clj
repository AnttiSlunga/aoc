(ns aoc.2026.puzzles.day3)

(defn find-squares [points]
  (let [point-set (set points)
        xs (sort (distinct (map first points)))
        ys (sort (distinct (map second points)))]
    (for [x1 xs
          x2 xs
          :when (< x1 x2)
          :let [side (- x2 x1)]
          y1 ys
          :let [y2 (+ y1 side)]
          :when (and (some #(= y2 %) ys)
                     (point-set [x1 y1])
                     (point-set [x1 y2])
                     (point-set [x2 y1])
                     (point-set [x2 y2]))]
      [[x1 y1] [x1 y2] [x2 y1] [x2 y2]])))

(defn find-all-squares [points]
  (let [point-set (set points)]
    (->> (for [[ax ay] points
               [bx by] points
               :when (not= [ax ay] [bx by])
               :let [dx (- bx ax)
                     dy (- by ay)
                     cx (- bx dy)
                     cy (+ by dx)
                     dx2 (- ax dy)
                     dy2 (+ ay dx)]
               :when (and (point-set [cx cy])
                          (point-set [dx2 dy2]))]
           (set [[ax ay] [bx by] [cx cy] [dx2 dy2]]))
         distinct)))

(defn find-trees [map height length]
  (loop
    [row 0
     coordinates []]
    (if (> row height)
      coordinates
      (let [trees-on-row
            (loop
              [column 0
               trees []]
              (if (> column length)
                trees
                (let [value (aoc.utils/from map row column)
                      trees (if (= value "#") (conj trees [row column]) trees)]
                  (recur (inc column)
                         trees))))
            coordinates (concat coordinates trees-on-row)]
        (recur (inc row)
               coordinates)))))

(defn part1 [& [year day test]]
  (let [map (aoc.utils/get-table-input year day (when test test))
        height (count map)
        length (count (first (first map)))
        all-trees (find-trees map height length)]
    (count (find-squares all-trees))))

(defn part2 [& [year day test]]
  (let [map (aoc.utils/get-table-input year day (when test test))
        height (count map)
        length (count (first (first map)))
        all-trees (find-trees map height length)]
    (count (find-all-squares all-trees))))
