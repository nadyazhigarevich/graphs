(ns undirected.eulerian
  (:require
    [clojure.set :as set]
    [undirected.connected :refer [connected?]]
    [undirected.edge :as e]
    [undirected.graph :as g]
    [undirected.route :as r :refer [make-route route]]))

(defn- vertex-degrees [graph]
  (frequencies (mapcat e/ends (g/edges graph))))

(defn odd-vertices [graph]
  (let [degrees (vertex-degrees graph)]
    (set (filter (fn [v] (odd? (get degrees v 0))) (g/vertices graph)))))

(defn eulerian? [graph]
  (and (connected? graph)
       (empty? (odd-vertices graph))))

(defn semi-eulerian? [graph]
  (and (connected? graph)
       (<= (count (odd-vertices graph)) 2)))

(defn- split-at-vertex [v vertices]
  (split-with (fn [u] (not= u v))
              vertices))

(defn rotate-cycle-to-start-from [route vertex]
  {:pre  [(r/contains-vertex? route vertex) (r/cycle? route)]
   :post [(= (r/length route) (r/length %)) (= vertex (r/start %))]}
  (if (= vertex (r/start route))
    route
    (let [[before after] (split-at-vertex vertex (r/vertices route))]
      (make-route (concat after (rest before) [vertex])))))

(defn merge-routes-at [r1 r2 v]
  {:pre [(r/contains-vertex? r1 v) (r/contains-vertex? r2 v) (r/cycle? r2)]}
  (let [[before after] (split-at-vertex v (r/vertices r1))
        middle (r/vertices (rotate-cycle-to-start-from r2 v))]
    (make-route (concat before middle (rest after)))))

(defn merge-routes [r1 r2]
  (let [common (set/intersection (set (r/vertices r1)) (set (r/vertices r2)))]
    (merge-routes-at r1 r2 (first common))))

(defn- adjacency-map [graph]
  (reduce (fn [adjacency edge]
            (let [[a b] (seq (e/ends edge))]
              (-> adjacency
                  (update a conj b)
                  (update b conj a))))
          (zipmap (g/vertices graph) (repeat #{}))
          (g/edges graph)))

(defn- remove-adjacency [adjacency v u]
  (-> adjacency
      (update v disj u)
      (update u disj v)))

(defn find-longest-route [graph start]
  {:pre [(g/contains-vertex? graph start)]}
  (loop [vertices [start]
         v start
         adjacency (adjacency-map graph)]
    (if (empty? (adjacency v))
      (make-route vertices)
      (let [next-v (first (adjacency v))]
        (recur (conj vertices next-v)
               next-v
               (remove-adjacency adjacency v next-v))))))

;; Шаги 1 и 2 алгоритма за один проход: вершины текущего маршрута лежат в стеке,
;; а когда у вершины не остаётся непройденных рёбер, она переносится в итоговый путь.
;; Если у вершины в стеке есть непройденные рёбра, от неё строится новый цикл,
;; который сразу оказывается вклеен в маршрут в этой вершине.
(defn- find-eulerian-path [graph start]
  {:pre [(g/contains-vertex? graph start)]}
  (loop [stack [start]
         path []
         adjacency (adjacency-map graph)]
    (if (empty? stack)
      (make-route (rseq path))
      (let [v (peek stack)]
        (if (empty? (adjacency v))
          (recur (pop stack) (conj path v) adjacency)
          (let [u (first (adjacency v))]
            (recur (conj stack u) path (remove-adjacency adjacency v u))))))))

(defn find-eulerian-cycle [graph]
  {:pre [(eulerian? graph)]}
  (find-eulerian-path graph (first (g/vertices graph))))

(defn find-eulerian-chain [graph]
  {:pre [(semi-eulerian? graph)]}
  (let [odd-vs (odd-vertices graph)
        start (if (empty? odd-vs)
                (first (g/vertices graph))
                (first odd-vs))]
    (find-eulerian-path graph start)))
