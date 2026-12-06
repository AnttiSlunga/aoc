(ns aoc.2026.puzzles.day5
  (:require [clojure.math.combinatorics :as combo]
            [clojure.string :as str]))

(def testi [["9"] ["*9"] ["/2"] ["1->9"] ["oct"] ["bksp"]])
(def oikea [["*7"] ["*9"] ["bksp"] ["0->9"] ["/3"] ["1->9"] ["oct"] ["3"] ["5"]])

(defn distinct-by [kf coll]
  (let [seen (atom #{})]
    (filter (fn [x]
              (let [k (kf x)]
                (if (@seen k)
                  false
                  (do (swap! seen conj k) true))))
            coll)))

(defn sort-and-distinct [coll]
  (->> coll
       (sort-by first)
       (distinct-by first)))

(defn combinations-with-repetition [coll n]
  (let [coll (sort-by str coll)]
    (letfn [(go [coll n]
              (cond
                (= n 0) '(())
                (empty? coll) '()
                :else (concat
                        (map #(cons (first coll) %) (go coll (dec n)))
                        (go (rest coll) n))))]
      (go coll n))))

(defn combinations-with-repetition-all-orders [coll n]
  (mapcat combo/permutations (combinations-with-repetition coll n)))

(defn push-button [button display]
  ;(println Button" pressed:" button "Current display:" display)
  (cond
    (= button "3") (if (= display 0) 3 (Integer/parseInt (str display "3")))
    (= button "5") (if (= display 0) 5 (Integer/parseInt (str display "5")))
    (= button "9") (if (= display 0) 9 (Integer/parseInt (str display "9")))
    (= button "*7") (int (* display 7))
    (= button "*9") (int (* display 9))
    (= button "/2") (int (/ display 2))
    (= button "/3") (int (/ display 3))
    (= button "0->9") (-> display str (str/replace "0" "9") Integer/parseInt)
    (= button "1->9") (-> display str (str/replace "1" "9") Integer/parseInt)
    (= button "oct") (Integer/parseInt (Integer/toOctalString display))
    (= button "bksp") (if (< display 10) 0 (quot display 10))
    :else "cosh"))


;; too high  22651
;; oikea 22560
(defn part1 [& [year day _]]
  (let [combo-1 oikea
        combo-2 (combinations-with-repetition-all-orders oikea 2)
        combo-3 (combinations-with-repetition-all-orders oikea 3)
        c1 (-> (loop
                 [display 0
                  buttons combo-1
                  numbers []]
                 (if (empty? buttons)
                   numbers
                   (let [button (first buttons)
                         new-display (push-button (first button) display)]
                     (recur display (rest buttons) (conj numbers new-display))))))
        c2 (-> (loop
                 [display 0
                  buttons combo-2
                  numbers []]
                 (if (empty? buttons)
                   numbers
                   (let [button (first buttons)
                         fbutton (first button)
                         sbutton (second button)
                         new-display (->> display
                                          (push-button (first fbutton))
                                          (push-button (first sbutton)))
                         _ (if (= 91 new-display) (println "91 reached with buttons" fbutton sbutton))]
                     (recur display (rest buttons) (conj numbers new-display))))))
        c3 (-> (loop
                 [display 0
                  buttons combo-3
                  numbers []]
                 (if (empty? buttons)
                   numbers
                   (let [button (first buttons)
                         fbutton (first button)
                         sbutton (second button)
                         tbutton (nth button 2)
                         new-display (->> display
                                          (push-button (first fbutton))
                                          (push-button (first sbutton))
                                          (push-button (first tbutton)))
                         _ (if (= 91 new-display) (println display " -- > 91 reached with buttons" fbutton sbutton tbutton))]
                     (recur display (rest buttons) (conj numbers new-display))))))]
    (apply + (sort (distinct (into (into c1 c2) c3)))))     )
