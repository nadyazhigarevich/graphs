(ns directed.networks.chain
  (:require [clojure.set :as set]
            [directed.arc :refer [arc make-arc]]
            [directed.networks.capacity :refer [arc-capacity feasible-flow?]]
            [directed.networks.network :as n]
            [utils :refer [all-distinct? consecutive-pairs]]))

(defn- error [message]
  (throw (Exception. ^String message)))

(defn make-elementary-chain
  "Создаёт элементарную цепь с заданными вершинами и дугами."
  [vertices arcs]
  {:pre [(all-distinct? vertices) (= (count vertices) (inc (count arcs)))]}
  (reduce (fn [chain [[u v] a]]
            (cond (= (arc u v) a) (update chain :forward-arcs conj a)
                  (= (arc v u) a) (update chain :backward-arcs conj a)
                  :else (error "Дуга не соответствует вершинам")))
          {:vertices      (vec vertices)
           :forward-arcs  #{}
           :backward-arcs #{}}
          (map vector
               (consecutive-pairs vertices)
               arcs)))

(defn elementary-chain
  "Создаёт элементарную цепь с заданными вершинами и дугами.
  Дуги заданы в виде пар вершин."
  [vertices & arcs]
  (make-elementary-chain vertices
                         (map make-arc arcs)))

(defn vertices
  "Возвращает последовательность вершин элементарной цепи."
  [chain]
  (:vertices chain))

(defn forward-arcs
  "Возвращает множество прямых дуг элементарной цепи."
  [chain]
  (:forward-arcs chain))

(defn backward-arcs
  "Возвращает множество обратных дуг элементарной цепи."
  [chain]
  (:backward-arcs chain))

(defn arcs
  "Возвращает множество дуг элементарной цепи."
  [chain]
  (set/union (forward-arcs chain) (backward-arcs chain)))

(defn start
  "Возвращает начало цепи"
  [chain]
  (first (vertices chain)))

(defn end
  "Возвращает конец цепи"
  [chain]
  (peek (vertices chain)))

(defn forward-arc?
  "Проверяет, что дуга является прямой дугой элементарной цепи."
  [chain arc]
  (contains? (forward-arcs chain) arc))

(defn backward-arc?
  "Проверяет, что дуга является обратной дугой элементарной цепи."
  [chain arc]
  (contains? (backward-arcs chain) arc))

(defn elementary-chain?
  "Проверяет, что цепь является элементарной цепью в сети."
  [network chain]
  (and (= (start chain) (n/source network))
       (= (end chain) (n/target network))
       (set/subset? (set (vertices chain)) (n/vertices network))
       (set/subset? (arcs chain) (n/arcs network))))

(defn elementary-chain-flow
  "Создаёт элементарный поток вдоль элементарной цепи."
  [value chain]
  (fn [a] (cond (forward-arc? chain a) value
                (backward-arc? chain a) (- value)
                :else 0)))

(defn augmenting?
  "Проверяет, что элементарная цепь является увеличивающей для потока."
  [network chain flow]
  (and (elementary-chain? network chain)
       (every? #(< (flow %) (arc-capacity network %)) (forward-arcs chain))
       (every? #(pos? (flow %)) (backward-arcs chain))))

(defn augmenting-value
  "Возвращает наибольшее возможное значение увеличения мощности потока
  вдоль элементарной цепи."
  [network chain flow]
  {:pre [(feasible-flow? network flow)]}
  (apply min (concat (map #(- (arc-capacity network %) (flow %)) (forward-arcs chain))
                     (map flow (backward-arcs chain)))))
