(ns directed.networks.min-cost-flow
  (:require [directed.all-paths :refer [all-shortest-paths-floyd]]
            [directed.arc :refer [reverse-arc]]
            [directed.graph :refer [contains-arc?]]
            [directed.networks.chain :as c :refer [elementary-chain? make-elementary-chain]]
            [directed.networks.flow :as f]
            [directed.networks.network :as n]
            [directed.networks.unit-cost :refer [residual-network route-unit-cost unit-cost]]
            [directed.route :as r]
            [directed.weighted-graph :refer [make-weighted-graph]]
            [utils :refer [???]]))

(defn- network->weighted-graph [network]
  (make-weighted-graph network (unit-cost network)))

(defn find-negative-cost-cycle
  "Находит в сети цикл с отрицательной удельной стоимостью.
  Возвращает nil, если такого цикла нет."
  [network]
  (let [wg (network->weighted-graph network)
        paths (???)]
    (first (for [v (n/vertices network)
                 :let [path (???)]
                 :when (???)]
             path))))

(defn find-min-cost-path
  "Находит в сети путь из источника в сток с минимальной удельной стоимостью."
  [network]
  (let [wg (network->weighted-graph network)
        paths (???)]
    (???)))

(defn path->elementary-chain
  "Строит по данному пути элементарную цепь."
  [network path]
  {:pre  (r/path? path)
   :post [(elementary-chain? network %)]}
  (make-elementary-chain (r/vertices path)
                         (map (fn [a] (???))
                              (r/arcs path))))

(defn find-min-cost-flow-busaker-gowen
  "Находит в сети поток заданной мощности с минимальной стоимостью
  с помощью алгоритма Басакера-Гоуэна.
  Если такого потока нет, возвращает nil."
  [network value]
  {:pre [(nil? (find-negative-cost-cycle network))]}
  (loop [f (constantly 0)]
    (if (???)
      f
      (let [rn (residual-network network f)
            path (???)]
        (if (nil? path)
          nil
          (???))))))