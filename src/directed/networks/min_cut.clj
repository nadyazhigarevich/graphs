(ns directed.networks.min-cut
  (:require [directed.arc :refer [from to]]
            [directed.networks.capacity :refer [arc-capacity feasible-flow?]]
            [directed.networks.cut :refer [make-cut]]
            [directed.networks.network :as n]))

(defn find-min-cut
  "Для максимального потока в сети находит разрез,
  пропускная способность которого равна мощности потока.
  Если поток не максимальный, возвращает nil."
  [network flow]
  {:pre [(feasible-flow? network flow)]}
  (loop [X #{(n/source network)}]
    (let [X' (into X (concat (for [v X
                                   a (n/outgoing-arcs network v)
                                   :when (< (flow a) (arc-capacity network a))]
                               (to a))
                             (for [v X
                                   a (n/incoming-arcs network v)
                                   :when (pos? (flow a))]
                               (from a))))]
      (cond (contains? X' (n/target network)) nil
            (= X X') (make-cut network X)
            :else (recur X')))))
