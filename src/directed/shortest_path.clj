(ns directed.shortest-path
  (:require [clojure.set :as set]
            [directed.graph :as g :refer [neighbours]]
            [directed.route :as r :refer [make-route]]
            [directed.weighted-graph :refer [arc-length]]))

(defn- error [message]
  (throw (Exception. ^String message)))

(defn path-from-to? [graph start end route]
  (and (r/path? route)
       (= start (r/start route))
       (= end (r/end route))
       (r/graph-contains-route? graph route)))

(defn path-info [distance-from-start previous-vertex]
  {:dist distance-from-start, :prev previous-vertex})

(defn distance [path-map v]
  (if (contains? path-map v)
    (:dist (path-map v))
    ##Inf))

(defn previous [path-map v]
  (:prev (path-map v)))

(defn- reachable? [path-map v]
  (< (distance path-map v) ##Inf))

(defn update-distances [graph path-map v neighbours]
  (let [dv (distance path-map v)]
    (for [u neighbours
          :let [d (+ dv (arc-length graph v u))]
          :when (< d (distance path-map u))]
      [u (path-info d v)])))

(defn backtrack-path [start end path-map]
  (loop [vertices (list end)]
    (let [v (first vertices)]
      (if (= start v)
        (make-route vertices)
        (recur (cons (previous path-map v) vertices))))))

(defn shortest-path-dijkstra [graph start end]
  {:pre  [(g/contains-vertex? graph start) (g/contains-vertex? graph end)]
   :post [(path-from-to? graph start end %)]}
  (loop [path-map {start (path-info 0 nil)}
         unmarked-vs (g/vertices graph)]
    (if (not-any? #(reachable? path-map %) unmarked-vs)
      (error "There is no path from start to end")
      (let [marked-v (apply min-key #(distance path-map %) unmarked-vs)
            next-unmarked-vs (disj unmarked-vs marked-v)]
        (if (= marked-v end)
          (backtrack-path start end path-map)
          (let [updates (update-distances graph path-map marked-v
                                          (set/intersection (neighbours graph marked-v)
                                                            next-unmarked-vs))]
            (recur (into path-map updates)
                   next-unmarked-vs)))))))

(defn- modified-dijkstra-path-map
  "Выполняет модифицированный алгоритм Дейкстры из вершины start,
  пока среди неокрашенных вершин есть достижимые.
  Возвращает итоговое отображение path-map."
  [graph start]
  (loop [path-map {start (path-info 0 nil)}
         unmarked-vs (g/vertices graph)]
    (if (not-any? #(reachable? path-map %) unmarked-vs)
      path-map
      (let [marked-v (apply min-key #(distance path-map %) unmarked-vs)
            updates (update-distances graph path-map marked-v
                                      (neighbours graph marked-v))
            updated-vs (set (map first updates))
            next-unmarked-vs (set/union (disj unmarked-vs marked-v) updated-vs)]
        (recur (into path-map updates)
               next-unmarked-vs)))))

(defn shortest-path-modified-dijkstra [graph start end]
  {:pre  [(g/contains-vertex? graph start) (g/contains-vertex? graph end)]
   :post [(path-from-to? graph start end %)]}
  (let [path-map (modified-dijkstra-path-map graph start)]
    (if (reachable? path-map end)
      (backtrack-path start end path-map)
      (error "There is no path from start to end"))))

(defn shortest-paths-from
  "Находит кратчайшие пути из вершины start во все достижимые из неё вершины графа.
  Возвращает отображение, где ключом является конечная вершина, а значением - путь."
  [graph start]
  {:pre [(g/contains-vertex? graph start)]}
  (let [path-map (modified-dijkstra-path-map graph start)]
    (into {} (map (fn [v] [v (backtrack-path start v path-map)])
                  (keys path-map)))))
