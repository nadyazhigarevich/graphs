(ns directed.networks.min-cost-flow
  (:require [directed.all-paths :refer [all-shortest-paths-floyd]]
            [directed.arc :refer [reverse-arc]]
            [directed.graph :refer [contains-arc?]]
            [directed.networks.chain :as c :refer [elementary-chain? make-elementary-chain]]
            [directed.networks.flow :as f]
            [directed.networks.network :as n]
            [directed.networks.unit-cost :refer [residual-network route-unit-cost unit-cost]]
            [directed.route :as r]
            [directed.weighted-graph :refer [make-weighted-graph]]))

(defn- network->weighted-graph [network]
  (make-weighted-graph network (unit-cost network)))

(defn find-negative-cost-cycle
  "Находит в сети цикл с отрицательной удельной стоимостью.
  Возвращает nil, если такого цикла нет."
  [network]
  (let [wg (network->weighted-graph network)
        paths (all-shortest-paths-floyd wg)]
    (first (for [v (n/vertices network)
                 :let [path (paths [v v])]
                 :when (and (some? path) (neg? (route-unit-cost network path)))]
             path))))

(defn find-min-cost-path
  "Находит в сети путь из источника в сток с минимальной удельной стоимостью."
  [network]
  (let [wg (network->weighted-graph network)
        paths (all-shortest-paths-floyd wg)]
    (paths [(n/source network) (n/target network)])))

(defn path->elementary-chain
  "Строит по данному пути элементарную цепь."
  [network path]
  {:pre  (r/path? path)
   :post [(elementary-chain? network %)]}
  (make-elementary-chain (r/vertices path)
                         (map (fn [a] (if (contains-arc? network a) a (reverse-arc a)))
                              (r/arcs path))))

(defn find-min-cost-flow-busaker-gowen
  "Находит в сети поток заданной мощности с минимальной стоимостью
  с помощью алгоритма Басакера-Гоуэна.
  Если такого потока нет, возвращает nil."
  [network value]
  {:pre [(nil? (find-negative-cost-cycle network))]}
  (loop [f (constantly 0)]
    (if (= value (f/flow-value network f))
      f
      (let [rn (residual-network network f)
            path (find-min-cost-path rn)]
        (if (nil? path)
          nil
          (let [chain (path->elementary-chain network path)
                av (min (c/augmenting-value network chain f)
                        (- value (f/flow-value network f)))]
            (recur (f/add-flow f (c/elementary-chain-flow av chain)))))))))