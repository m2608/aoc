(ns aoc23-12
  (:require [clojure.string :as str]))

(def data1
  (str/join "\n"
            ["???.### 1,1,3"
             ".??..??...?##. 1,1,3"
             "?#?#?#?#?#?#?#? 1,3,1,6"
             "????.#...#... 4,1,1"
             "????.######..#####. 1,6,5"
             "?###???????? 3,2,1"]))

(def data (slurp "aoc23_12.txt"))

(defn unfold-line
  "Повторяет строку несколько раз, соединяя полученные строки
  разделителем."
  [line n delim]
  (str/join delim (repeat n line)))

(defn parse-data
  "Парсит входные данные, дополнительно применяя для шаблонов
  и групп модифицирующие функции."
  [data springs-fn sizes-fn]
  (map (fn [line]
         (let [[springs sizes] (str/split line #" ")]
           [(vec (springs-fn springs))
            (map parse-long (str/split (sizes-fn sizes) #","))]))
       (str/split-lines data)))

(defn parse1
  "Функция парсинга для первой части."
  [data]
  (parse-data data identity identity))

(defn parse2
  "Функция парсинга для второй части. Шаблон и группы повторяем по 5 раз
  через разделитель."
  [data]
  (parse-data data #(unfold-line % 5 "?") #(unfold-line % 5 ",")))


(defn bad-springs
  "Проверяет, можно ли в начале шаблона разместить группу размера `size`."
  [springs size]
  (or
    ;; Если после группы нужного размера идёт символ "#", то разделитель
    ;; вставить уже некуда. 
    (= (get springs size) \#)
    ;; Если внутри группы есть разделитель, группу сформировать нельзя.
    (< -1 (.indexOf springs \.) size)))


(defn consume-group
  "Для каждого варианта размещения группы в шаблоне возвращает остаток шаблона.
  Последовательно двигаемся по шаблону `springs`, формируя на каждом шаге
  оставшуюся часть шаблона (если это возможно)."
  [springs size]
  (loop [s springs acc []]
    (if (< (count s) size) acc
      (recur
        ;; Если первый символ "#", значит дальше идти не можем,
        ;; передаем пустой вектов в следующую итерацию. Иначе -
        ;; смещаемся по шаблону.
        (if (= (first s) \#)
          []
          (subvec s 1))
        ;; Если текущий шаблон не подходит, то ничего не добавляем
        ;; в аккумулятор - иначе добавляем нужный остаток шаблона.
        (if (bad-springs s size)
          acc
          (conj acc (into [] (drop (inc size) s))))))))

(def ^{:doc "Считает возможное количество размещений групп по шаблону."
       :arglists '([springs sizes])}
  count-arrangements
  (memoize
    (fn [springs sizes]
      (if (empty? sizes)
        ;; Если больше групп нет, то проверяем, что шаблон тоже закончился
        ;; (т.е. в `springs` остались только "?" и разделители ".".
        (if (neg? (.indexOf springs \#)) 1 0)
        ;; Формируем остатки для первой группы, а затем рекурсивно проходимся
        ;; по этим остаткам.
        (apply + (map #(count-arrangements % (rest sizes))
                      (consume-group springs (first sizes))))))))

(defn sum-arrangements
  "Вычисляет сумму возможного числа размещений для списка шаблонов и групп."
  [parsed-data]
  (reduce + (mapv #(apply count-arrangements %) parsed-data)))

(let [parsed1 (parse1 data)
      parsed2 (parse2 data)]
  (println (sum-arrangements parsed1))
  (println (sum-arrangements parsed2)))
