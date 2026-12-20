(ns directed.networks.unit-cost
  (:require [directed.arc :refer [arc reverse-arc]]
            [directed.networks.capacity :refer [arc-capacity make-capacity-network]]
            [directed.networks.network :as n :refer [arcs make-network]]
            [directed.route :as r]))

(defn make-unit-cost-network
  "Создаёт сеть с удельной стоимостью."
  [network unit-cost]
  (assoc network
    :unit-cost (into {} (map (fn [a] [a (unit-cost a)])
                             (arcs network)))))

(defn unit-cost-network
  "Создаёт сеть с данными источником, стоком, вершинами
  и дугами с пропускной способностью и удельной стоимостью.
  Дуги заданы в виде четвёрок:
  (начало, конец, пропускная способность, удельная стоимость)."
  [source target vertices & capacity-unit-cost-arcs]
  (let [arcs (map (fn [[a b _ _]] (arc a b))
                  capacity-unit-cost-arcs)
        network (make-network source target vertices arcs)
        capacity (into {} (map (fn [[a b c _]] [(arc a b) c])
                               capacity-unit-cost-arcs))
        capacity-network (make-capacity-network network capacity)
        unit-cost (into {} (map (fn [[a b _ uc]] [(arc a b) uc])
                                capacity-unit-cost-arcs))]
    (make-unit-cost-network capacity-network unit-cost)))

(defn unit-cost
  "Возвращает удельную стоимость сети в виде отображения,
  в котором каждой дуге соответствует значение удельной стоимости на этой дуге."
  [network]
  (:unit-cost network))

(defn arc-unit-cost
  "Возвращает удельную стоимость дуги."
  [network arc]
  ((unit-cost network) arc))

(defn flow-cost
  "Возвращает стоимость потока."
  [network flow]
  (reduce + (map #(* (flow %) (arc-unit-cost network %)) (arcs network))))

(defn route-unit-cost
  "Возвращает удельную стоимость маршрута."
  [network route]
  (reduce + (map (unit-cost network) (r/arcs route))))

(defn residual-network
  "Возвращает граф модифицированных стоимостей."
  [network flow]
  (let [arc-map (into {}
                      (mapcat
                        (fn [arc]
                          (let [arc-flow (flow arc)
                                c (arc-capacity network arc)
                                d (arc-unit-cost network arc)]
                            (cond
                              (zero? arc-flow)
                              [[arc {:capacity  c
                                     :unit-cost d}]]

                              (= arc-flow c)
                              [[(reverse-arc arc) {:capacity  c
                                                   :unit-cost (- d)}]]

                              (< 0 arc-flow c)
                              [[arc {:capacity  (- c arc-flow)
                                     :unit-cost d}]
                               [(reverse-arc arc) {:capacity  arc-flow
                                                   :unit-cost (- d)}]])))
                        (n/arcs network)))
        capacity (update-vals arc-map :capacity)
        unit-cost (update-vals arc-map :unit-cost)
        net (make-network (n/source network)
                          (n/target network)
                          (n/vertices network)
                          (keys arc-map))]
    (make-unit-cost-network (make-capacity-network net
                                                   capacity)
                            unit-cost)))
