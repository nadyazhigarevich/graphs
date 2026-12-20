(ns directed.networks.max-flow
  (:require [directed.arc :refer [from other-end to]]
            [directed.networks.capacity :refer [arc-capacity feasible-flow?]]
            [directed.networks.chain :as c]
            [directed.networks.flow :as f]
            [directed.networks.network :as n]
            [utils :refer [???]]))

(defn augmenting-arcs
  "Находит дуги, инцидентные с данной вершиной,
  которые могут стать частью увеличивающей цепи.
  Возвращает набор пар, в которых первый элемент - вершина, инцидентная данной,
  а второй элемент - соединяющая дуга."
  [network marked-vs flow vertex]
  (concat (for [arc (???)
                :let [u (???)]
                :when (not (contains? marked-vs u))
                :when (???)]
            [u arc])
          (for [arc (???)
                :let [u (???)]
                :when (not (contains? marked-vs u))
                :when (???)]
            [u arc])))

(defn backtrack-chain
  "Строит увеличивающую элементарную цепь на основе меток вершин."
  [network chain-map]
  (loop [vertices [(???)]
         arcs []]
    (let [v (first vertices)]
      (if (= (???) v)
        (c/make-elementary-chain vertices arcs)
        (let [arc (???)
              u (???)]
          (recur (???)
                 (???)))))))

(defn find-augmenting-chain
  "Находит увеличивающую цепь для потока.
  Если такой цепи не существует, возвращает nil."
  [network flow]
  {:pre  [(feasible-flow? network flow)]
   :post [(or (nil? %) (c/augmenting? network % flow))]}
  (loop [chain-map {(???) nil}
         frontier-vs #{(???)}]
    (cond (contains? chain-map (???)) (backtrack-chain network chain-map)
          (empty? frontier-vs) nil
          :else (let [marked-vs (set (keys chain-map))
                      v (???)
                      chain-map-updates (augmenting-arcs network marked-vs flow v)]
                  (recur (???)
                         (???))))))

(defn find-max-flow-ford-fulkerson
  "Находит в сети допустимый поток максимальной мощности
  с помощью алгоритма Форда-Фалкерсона."
  [network]
  (loop [flow (constantly 0)]
    (let [chain (???)]
      (if (???)
        flow
        (let [value (???)
              chain-flow (???)]
          (recur (???)))))))
