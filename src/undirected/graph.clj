(ns undirected.graph
  (:require [clojure.set :as set]
            [directed.arc :as a]
            [directed.graph :as dg]
            [undirected.edge :as e :refer [edge make-edge]]
            [utils :refer [all-distinct? pairs]]))

;; Неориентированный граф хранится так же, как ориентированный: {:vertices ... :arcs ...}.
;; Каждое ребро {u, v} представлено парой дуг (u, v) и (v, u).

(defn- edge->arcs [edge]
  (let [[u v] (seq (e/ends edge))]
    [(a/arc u v) (a/arc v u)]))

(defn- arc->edge [arc]
  (make-edge (a/ends arc)))

(defn make-graph [vertices edges]
  (assert (all-distinct? vertices), "Все вершины графа должны быть различны")
  (assert (all-distinct? edges), "Все рёбра графа должны быть различны")
  (let [vertex-set (set vertices)]
    (assert (every? (fn [e] (set/subset? (e/ends e) vertex-set)) edges)
            "Рёбра должны соединять вершины графа")
    (dg/make-graph vertex-set (mapcat edge->arcs edges))))

(defn graph [vertices & vertex-pairs]
  (make-graph vertices
              (map make-edge vertex-pairs)))

(defn vertices [graph]
  (dg/vertices graph))

(defn edges [graph]
  (set (map arc->edge (dg/arcs graph))))

(defn contains-vertex? [graph vertex]
  (dg/contains-vertex? graph vertex))

(defn contains-edge? [graph edge]
  (dg/contains-arc? graph (first (edge->arcs edge))))

(defn order [graph]
  (count (vertices graph)))

(defn edge-count [graph]
  (quot (count (dg/arcs graph)) 2))

(defn adjacent-vertices [graph vertex]
  {:pre [(contains-vertex? graph vertex)]}
  (dg/neighbours graph vertex))

(defn incident-edges [graph vertex]
  {:pre [(contains-vertex? graph vertex)]}
  (set (map (fn [v] (edge vertex v)) (adjacent-vertices graph vertex))))

(defn adjacent? [graph v1 v2]
  {:pre [(contains-vertex? graph v1) (contains-vertex? graph v2)]}
  (contains? (adjacent-vertices graph v1) v2))

(defn degree [graph vertex]
  (count (adjacent-vertices graph vertex)))

(defn degrees [graph]
  (map (fn [vertex] (degree graph vertex)) (vertices graph)))

(defn pendant? [graph vertex]
  (= 1 (degree graph vertex)))

(defn isolated? [graph vertex]
  (= 0 (degree graph vertex)))

(defn empty-graph? [graph]
  (empty? (dg/arcs graph)))

(defn empty-graph [vertices]
  (make-graph vertices []))

(defn complete-graph? [graph]
  (every? (fn [[v1 v2]] (adjacent? graph v1 v2)) (pairs (vec (vertices graph)))))

(defn complete-graph [vertices]
  (make-graph vertices (map (fn [[v1 v2]] (edge v1 v2)) (pairs (vec (set vertices))))))

(defn one-edge-graph [edge]
  (make-graph (vec (e/ends edge)) [edge]))

;; Дуги неориентированного графа идут парами, поэтому операции над множествами дуг
;; дают снова неориентированный граф.

(defn subgraph? [g1 g2]
  (dg/subgraph? g1 g2))

(defn union [g1 g2]
  (dg/make-graph (set/union (vertices g1) (vertices g2))
                 (set/union (dg/arcs g1) (dg/arcs g2))))

(defn intersection [g1 g2]
  (dg/make-graph (set/intersection (vertices g1) (vertices g2))
                 (set/intersection (dg/arcs g1) (dg/arcs g2))))

(defn difference [g1 g2]
  (dg/make-graph (vertices g1) (set/difference (dg/arcs g1) (dg/arcs g2))))

(defn add-edge [graph edge]
  (dg/make-graph (set/union (vertices graph) (e/ends edge))
                 (into (dg/arcs graph) (edge->arcs edge))))

(defn remove-edge [graph edge]
  (dg/make-graph (vertices graph) (apply disj (dg/arcs graph) (edge->arcs edge))))

(defn disjoint? [g1 g2]
  (empty? (vertices (intersection g1 g2))))

(defn mutually-disjoint? [graphs]
  (every? (fn [[g1 g2]] (disjoint? g1 g2)) (pairs graphs)))
