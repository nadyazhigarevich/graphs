(ns directed.networks.max-flow
  (:require [directed.arc :refer [from other-end to]]
            [directed.networks.capacity :refer [arc-capacity feasible-flow?]]
            [directed.networks.chain :as c]
            [directed.networks.flow :as f]
            [directed.networks.network :as n]))

(defn augmenting-arcs
  "Находит дуги, инцидентные с данной вершиной,
  которые могут стать частью увеличивающей цепи.
  Возвращает набор пар, в которых первый элемент - вершина, инцидентная данной,
  а второй элемент - соединяющая дуга."
  [network marked-vs flow vertex]
  (concat (for [arc (n/outgoing-arcs network vertex)
                :let [u (to arc)]
                :when (not (contains? marked-vs u))
                :when (< (flow arc) (arc-capacity network arc))]
            [u arc])
          (for [arc (n/incoming-arcs network vertex)
                :let [u (from arc)]
                :when (not (contains? marked-vs u))
                :when (pos? (flow arc))]
            [u arc])))

(defn backtrack-chain
  "Строит увеличивающую элементарную цепь на основе меток вершин."
  [network chain-map]
  (loop [vertices [(n/target network)]
         arcs []]
    (let [v (first vertices)]
      (if (= (n/source network) v)
        (c/make-elementary-chain vertices arcs)
        (let [arc (chain-map v)
              u (other-end arc v)]
          (recur (cons u vertices)
                 (cons arc arcs)))))))

(defn find-augmenting-chain
  "Находит увеличивающую цепь для потока.
  Если такой цепи не существует, возвращает nil."
  [network flow]
  {:pre  [(feasible-flow? network flow)]
   :post [(or (nil? %) (c/augmenting? network % flow))]}
  (loop [chain-map {(n/source network) nil}
         frontier-vs #{(n/source network)}]
    (cond (contains? chain-map (n/target network)) (backtrack-chain network chain-map)
          (empty? frontier-vs) nil
          :else (let [marked-vs (set (keys chain-map))
                      v (first frontier-vs)
                      chain-map-updates (augmenting-arcs network marked-vs flow v)]
                  (recur (into chain-map chain-map-updates)
                         (into (disj frontier-vs v) (map first chain-map-updates)))))))

(defn find-max-flow-ford-fulkerson
  "Находит в сети допустимый поток максимальной мощности
  с помощью алгоритма Форда-Фалкерсона."
  [network]
  (loop [flow (constantly 0)]
    (let [chain (find-augmenting-chain network flow)]
      (if (nil? chain)
        flow
        (let [value (c/augmenting-value network chain flow)
              chain-flow (c/elementary-chain-flow value chain)]
          (recur (f/add-flow flow chain-flow)))))))
