(ns directed.networks.cycle
  (:require [directed.arc :refer [arc make-arc]]
            [utils :refer [all-distinct? consecutive-pairs]]))

(defn- error [message]
  (throw (Exception. ^String message)))

(defn make-elementary-cycle
  "Создаёт элементарный цикл с заданными вершинами и дугами."
  [vertices arcs]
  {:pre [(= (first vertices) (last vertices)) (all-distinct? (rest vertices)) (= (count vertices) (inc (count arcs)))]}
  (reduce (fn [cycle [[u v] a]]
            (cond (= (arc u v) a) (update cycle :forward-arcs conj a)
                  (= (arc v u) a) (update cycle :backward-arcs conj a)
                  :else (error "Дуга не соответствует вершинам")))
          {:vertices      (vec vertices)
           :forward-arcs  #{}
           :backward-arcs #{}}
          (map vector
               (consecutive-pairs vertices)
               arcs)))

(defn elementary-cycle
  "Создаёт элементарный цикл с заданными вершинами и дугами.
  Дуги заданы в виде пар вершин."
  [vertices & arcs]
  (make-elementary-cycle vertices
                         (map make-arc arcs)))
