(ns directed.networks.min-cost-flow-2
  (:require [directed.all-paths :refer [collect-path initial-path-map update-path-length]]
            [directed.arc :refer [reverse-arc]]
            [directed.graph :refer [contains-arc?]]
            [directed.networks.any-flow :refer [find-flow-ford-fulkerson]]
            [directed.networks.chain :as c]
            [directed.networks.cycle :refer [make-elementary-cycle]]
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
        path-map (reduce (fn [path-map p]
                           (into path-map (update-path-length wg path-map p)))
                         (initial-path-map wg)
                         (n/vertices wg))]
    (first (for [v (n/vertices network)
                 :when (contains? path-map [v v])
                 :let [path (collect-path path-map v v)]
                 :when (neg? (route-unit-cost network path))]
             path))))

(defn cycle->elementary-cycle
  "Строит по данному циклу элементарный цикл."
  [network cycle]
  {:pre (r/circuit? cycle)}
  (make-elementary-cycle (r/vertices cycle)
                         (map (fn [a] (if (contains-arc? network a) a (reverse-arc a)))
                              (r/arcs cycle))))

(defn find-min-cost-flow-klein
  "Находит в сети поток заданной мощности с минимальной стоимостью
  с помощью алгоритма Клейна.
  Если такого потока нет, возвращает nil."
  [network required-value]
  (let [initial-flow (find-flow-ford-fulkerson network required-value)]
    (when (some? initial-flow)
      (loop [f initial-flow]
        (assert (= required-value (f/flow-value network f)))
        (let [rn (residual-network network f)
              cycle (find-negative-cost-cycle rn)]
          (if (nil? cycle)
            f
            (let [chain (cycle->elementary-cycle network cycle)
                  av (c/augmenting-value network chain f)
                  chain-flow (c/elementary-chain-flow av chain)]
              (recur (f/add-flow f chain-flow)))))))))
