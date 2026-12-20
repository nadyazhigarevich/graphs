(ns directed.networks.any-flow
  (:require [directed.networks.chain :as c]
            [directed.networks.flow :as f]
            [directed.networks.max-flow :refer [find-augmenting-chain]]))

(defn find-flow-ford-fulkerson
  "Находит в сети допустимый поток заданной мощности
  с помощью алгоритма Форда-Фалкерсона."
  [network required-value]
  (loop [flow (constantly 0)]
    (let [value-diff (- required-value (f/flow-value network flow))]
      (if (zero? value-diff)
        flow
        (let [chain (find-augmenting-chain network flow)]
          (if (nil? chain)
            nil
            (let [aug-value (c/augmenting-value network chain flow)
                  value (min aug-value value-diff)
                  chain-flow (c/elementary-chain-flow value chain)]
              (recur (f/add-flow flow chain-flow)))))))))
