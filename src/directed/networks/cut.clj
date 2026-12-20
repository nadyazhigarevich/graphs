(ns directed.networks.cut
  (:require [clojure.set :as set]
            [directed.arc :refer [from to]]
            [directed.networks.capacity :refer [capacity]]
            [directed.networks.network :as n]))

(defn make-cut
  "Создаёт разрез по данному подмножеству вершин"
  [network vertex-set]
  {:pre [(set? vertex-set) (set/subset? vertex-set (n/vertices network))
         (contains? vertex-set (n/source network)) (not (contains? vertex-set (n/target network)))]}
  {:source-vertices vertex-set
   :target-vertices (set/difference (n/vertices network) vertex-set)})

(defn source-vertices
  "Возвращает часть разреза, включающую источник."
  [cut]
  (:source-vertices cut))

(defn target-vertices
  "Возвращает часть разреза, включающую сток."
  [cut]
  (:target-vertices cut))

(defn cut-forward-arcs
  "Возвращает дуги, идущие через разрез в прямом направлении (от источника к стоку)."
  [network cut]
  (set/select #(and (contains? (source-vertices cut) (from %))
                    (contains? (target-vertices cut) (to %)))
              (n/arcs network)))

(defn cut-backward-arcs
  "Возвращает дуги, идущие через разрез в обратном направлении (от стока к источнику)."
  [network cut]
  (set/select #(and (contains? (target-vertices cut) (from %))
                    (contains? (source-vertices cut) (to %)))
              (n/arcs network)))

(defn cut-divergence
  "Возвращает дивергенцию потока на разрезе."
  [network flow cut]
  (- (reduce + (map flow (cut-forward-arcs network cut)))
     (reduce + (map flow (cut-backward-arcs network cut)))))

(defn cut-capacity
  "Возвращает пропускную способность разреза."
  [network cut]
  (reduce + (map (capacity network) (cut-forward-arcs network cut))))
