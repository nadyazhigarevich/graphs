(ns directed.networks.any-flow
  (:require [directed.networks.chain :as c]
            [directed.networks.flow :as f]
            [directed.networks.max-flow :refer [find-augmenting-chain]]
            [utils :refer [???]]))

(defn find-flow-ford-fulkerson
  "Находит в сети допустимый поток заданной мощности
  с помощью алгоритма Форда-Фалкерсона."
  [network required-value]
  (loop [flow (constantly 0)]
    (let [value-diff (???)]
      (if (???)
        flow
        (let [chain (???)]
          (if (nil? chain)
            nil
            (let [aug-value (???)
                  value (???)
                  chain-flow (???)]
              (recur (???)))))))))
