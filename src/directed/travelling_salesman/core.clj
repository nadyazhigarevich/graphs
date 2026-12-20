(ns directed.travelling-salesman.core
  (:require [clojure.set :as set]
            [directed.graph :as g]
            [directed.route :as r :refer [make-route]]
            [directed.travelling-salesman.node :as n]
            [directed.travelling-salesman.route :refer [hamiltonian-cycle?]]
            [directed.weighted-graph :as wg]
            [utils :refer [pairs]]))

(defn shortest-hamiltonian-cycle-little
  "Находит в данном графе гамильтонов цикл наименьшей стоимости с помощью алгоритма Литтла."
  [graph]
  {:post [(hamiltonian-cycle? graph %)]}
  (loop [best-length ##Inf
         best-cycle nil
         nodes #{(n/all-cycles-node graph)}]
    (let [nodes-to-consider (set/select #(< (n/lower-bound %) best-length) nodes)]
      (if (empty? nodes-to-consider)
        best-cycle
        (let [node (apply min-key n/lower-bound nodes-to-consider)
              remaining-nodes (disj nodes-to-consider node)]
          (if (n/leaf? node)
            (let [new-cycle (n/get-cycle node)
                  new-length (wg/route-length graph new-cycle)]
              (assert (= new-length (n/lower-bound node)))
              (if (< new-length best-length)
                (recur new-length
                       new-cycle
                       remaining-nodes)
                (recur best-length
                       best-cycle
                       remaining-nodes)))
            (recur best-length
                   best-cycle
                   (into remaining-nodes (n/branch-on-highest-penalty-arc node)))))))))

(defn- permutations [items]
  (if (empty? items)
    [[]]
    (for [x items
          p (permutations (remove #{x} items))]
      (cons x p))))

(defn shortest-hamiltonian-cycle-brute-force
  "Находит в данном графе гамильтонов цикл наименьшей стоимости методом полного перебора."
  [graph]
  {:post [(hamiltonian-cycle? graph %)]}
  (let [[v & others] (seq (g/vertices graph))
        cycles (->> (permutations others)
                    (map #(make-route (concat [v] % [v])))
                    (filter #(r/graph-contains-route? graph %)))]
    (when (seq cycles)
      (apply min-key #(wg/route-length graph %) cycles))))

(defn random-complete-graph
  "Создаёт полный ориентированный граф порядка n со случайными весами дуг от 1 до max-weight."
  [n max-weight]
  (let [vertices (range 1 (inc n))]
    (apply wg/weighted-graph vertices
           (mapcat (fn [[a b]] [[a b (inc (rand-int max-weight))]
                                [b a (inc (rand-int max-weight))]])
                   (pairs vertices)))))

(defn compare-little-with-brute-force
  "Находит кратчайший гамильтонов цикл в случайном полном графе порядка n
  алгоритмом Литтла и полным перебором, выводит время работы каждого способа."
  [n]
  (let [graph (random-complete-graph n 100)]
    (println "Little:")
    (let [little (time (shortest-hamiltonian-cycle-little graph))]
      (println "Brute force:")
      (let [brute-force (time (shortest-hamiltonian-cycle-brute-force graph))]
        [(wg/route-length graph little)
         (wg/route-length graph brute-force)]))))

(comment
  (compare-little-with-brute-force 8)
  (compare-little-with-brute-force 10))
