(ns undirected.minimum-spanning-tree
  (:require [undirected.connected :refer [connected-vertices? connected?]]
            [undirected.edge :as e]
            [undirected.graph :as g :refer [add-edge empty-graph]]
            [undirected.tree :refer :all]
            [undirected.weighted-graph :refer [make-weighted-graph weights]]))

(defn spanning-tree? [graph tree]
  {:pre [(connected? graph)]}
  (and (= (g/vertices graph) (g/vertices tree))
       (g/subgraph? tree graph)
       (tree? tree)))

(defn edge-incident-some-edge? [graph edge]
  {:pre [(not (g/contains-edge? graph edge))]}
  (boolean (some (fn [e] (e/edges-incident? e edge)) (g/edges graph))))

(defn edge-creates-cycle? [graph edge]
  {:pre [(not (g/contains-edge? graph edge))]}
  (let [[a b] (seq (e/ends edge))]
    (and (g/contains-vertex? graph a)
         (g/contains-vertex? graph b)
         (connected-vertices? graph a b))))

(defn minimum-spanning-tree-prim [graph]
  {:pre  [(connected? graph)]
   :post [(spanning-tree? graph %)]}
  ;; Рёбра нумеруются в порядке возрастания веса, поэтому кандидаты хранятся
  ;; в отсортированном множестве номеров, и минимальный из них всегда первый.
  ;; Дерево связно, поэтому ребро, инцидентное ему, образует цикл тогда и только тогда,
  ;; когда оба его конца уже в дереве.
  (let [edges (vec (sort-by (weights graph) (g/edges graph)))
        vertex-indices (reduce (fn [m i]
                                 (reduce (fn [m v] (update m v (fnil conj []) i))
                                         m
                                         (e/ends (edges i))))
                               {}
                               (range (count edges)))
        add-candidates (fn [candidates vertex tree-vertices]
                         (into candidates
                               (remove (fn [i] (every? tree-vertices (e/ends (edges i)))))
                               (vertex-indices vertex)))
        first-edge (first edges)
        tree-vertices (e/ends first-edge)]
    (loop [tree-vertices tree-vertices
           tree-edges [first-edge]
           candidates (reduce (fn [c v] (add-candidates c v tree-vertices))
                              (sorted-set)
                              tree-vertices)]
      (if (= (count tree-edges) (dec (g/order graph)))
        (make-weighted-graph (g/make-graph (g/vertices graph) tree-edges) (weights graph))
        (let [i (first candidates)
              edge (edges i)
              new-vertex (first (remove tree-vertices (e/ends edge)))]
          (if new-vertex
            (let [tree-vertices (conj tree-vertices new-vertex)]
              (recur tree-vertices
                     (conj tree-edges edge)
                     (add-candidates (disj candidates i) new-vertex tree-vertices)))
            (recur tree-vertices tree-edges (disj candidates i))))))))

(defn minimum-spanning-tree-kruskal [graph]
  {:pre  [(connected? graph)]
   :post [(spanning-tree? graph %)]}
  (loop [g (empty-graph (g/vertices graph))
         remaining-edges (sort-by (weights graph) (g/edges graph))]
    (if (edge-count-tree? g)
      (make-weighted-graph g (weights graph))
      (let [edge (first remaining-edges)]
        (recur (if (edge-creates-cycle? g edge) g (add-edge g edge))
               (rest remaining-edges))))))
