(require '[clojure.string :as str])

(def data-test (str/join "\n" '(57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76)))

(defn parse-data
  [text]
  (->> text
       (str/split-lines)
       (map Integer/parseInt)))

(defn calculate
  "Считает произведение трёх самых редких чисел из списка. После сортировки
  можно указать дополнительную функциюю, преобразующую список. Например,
  если передать функцию `reverse`, то получится произведение трёх самых частых чисел."
  [data mod-fn]
  (->> data
       frequencies
       (sort-by second)
       mod-fn
       (take 3)
       (map first)
       (reduce *)))

(defn part1
  [data]
  (calculate data reverse))

(defn part2
  [data]
  (calculate data identity))

(let [data (parse-data (slurp "aoc26_01.txt"))]
  (println (part1 data))
  (println (part2 data)))
