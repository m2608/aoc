(require '[clojure.string :as str])

(def waypoints "roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv")
(def prog-test1 "obbvb")
(def prog-test2 "rybryb")

(defn get-distance
  "Получает расстояние до указанной метки."
  [waypoints mark]
  (->> (next waypoints)
       (take-while #(not= % mark))
       count
       inc))

(defn part1
  "Первая часть: считает сумму расстояний до меток в `prog`."
  [prog waypoints]
  (second
    (reduce (fn [[wps n] mark]
              (let [len (get-distance wps mark)]
                [(drop len wps) (+ n len)]))
            [(cycle waypoints) 0]
            prog)))

(defn get-max-distance
  "Получает максимальное расстояние для меток из списка. Возвращает
  пару из самой метки и расстояния до неё."
  [wps prog]
  (->> (set prog)
       (map #(vector % (get-distance wps %)))
       (apply max-key second)))

(defn part2
  "Вторая часть: считаем сумму расстояний до меток в `prog`. На каждом
  шаге из `prog` берётся метка, расстояние до которой максимальное."
  [prog waypoints]
  (loop [prog prog
         wps (cycle waypoints)
         distance 0]
    (if (empty? prog) distance
      (let [[m d] (get-max-distance wps prog)]
        (recur (str/replace-first prog m "")
               (drop d wps)
               (+ distance d))))))

(let [data (str/trim-newline (slurp "aoc26_02.txt"))]
  (println (part1 data waypoints))
  (println (part2 data waypoints)))


