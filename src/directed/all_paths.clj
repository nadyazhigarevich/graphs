(ns directed.all-paths
  (:require [directed.arc :refer [end ends]]
            [directed.graph :as g]
            [directed.route :as r :refer [make-route]]
            [directed.weighted-graph :refer [weights]]))

(defn path-info [value step]
  {:value value
   :step  step})

(defn value [path-map i j]
  (:value (path-map [i j])))

(defn step [path-map i j]
  (:step (path-map [i j])))

(defn initial-path-map [graph]
  (into {} (map (fn [[arc length]] [(ends arc) (path-info length (end arc))])
                (weights graph))))

(defn- print-path-map [graph path-map]
  (let [vertices (sort (g/vertices graph))]
    (doseq [i vertices]
      (doseq [j vertices]
        (print (format "%5s" (or (value path-map i j) "nil"))))
      (println)))
  (println))

(defn update-path-length [graph path-map p]
  ;(print-path-map graph path-map)
  (let [distance (fn [i j] (or (value path-map i j) ##Inf))]
    (for [i (g/vertices graph)
          j (g/vertices graph)
          :let [d (+ (distance i p) (distance p j))]
          :when (< d (distance i j))]
      [[i j] (path-info d (step path-map i p))])))

(defn update-path-width [graph path-map p]
  ;(print-path-map graph path-map)
  (let [min-width (fn [i j] (or (value path-map i j) ##-Inf))]
    (for [i (g/vertices graph)
          j (g/vertices graph)
          :let [m (min (min-width i p) (min-width p j))]
          :when (> m (min-width i j))]
      [[i j] (path-info m (step path-map i p))])))

(defn collect-path [path-map start end]
  (if (not (contains? path-map [start end]))
    nil
    (loop [vertices [start]]
      (let [v (peek vertices)]
        (cond (and (= v end)
                   (> (count vertices) 1)) (make-route vertices)
              (some #{v} (pop vertices)) nil
              :else (recur (conj vertices (step path-map v end))))))))

(defn collect-all-paths [graph path-map]
  (into {} (for [i (g/vertices graph)
                 j (g/vertices graph)]
             [[i j] (collect-path path-map i j)])))

(defn- floyd-path-maps
  "Возвращает последовательность отображений path-map,
  полученных на каждой итерации алгоритма, начиная с исходного."
  [graph update-path-map]
  (reductions (fn [path-map p]
                (into path-map (update-path-map graph path-map p)))
              (initial-path-map graph)
              (g/vertices graph)))

(defn- all-paths-floyd [graph update-path-map]
  (let [final-path-map (last (floyd-path-maps graph update-path-map))]
    (collect-all-paths graph final-path-map)))

(defn negative-circuit
  "Возвращает контур отрицательной длины, если на диагонали
  данного отображения path-map есть отрицательное значение, иначе nil."
  [graph path-map]
  (some (fn [v]
          (when (neg? (or (value path-map v v) 0))
            (collect-path path-map v v)))
        (g/vertices graph)))

(defn find-negative-circuit
  "Находит в графе контур отрицательной длины с помощью алгоритма Флойда.
  Если такого контура нет, возвращает nil."
  [graph]
  (some #(negative-circuit graph %)
        (floyd-path-maps graph update-path-length)))

(defn all-shortest-paths-floyd [graph]
  (when-let [circuit (find-negative-circuit graph)]
    (println "Error: graph contains a negative circuit" (r/vertices circuit)))
  (all-paths-floyd graph update-path-length))

(defn all-widest-paths-floyd [graph]
  (all-paths-floyd graph update-path-width))

(defn route-width [graph route]
  (reduce min (map (weights graph) (r/arcs route))))
