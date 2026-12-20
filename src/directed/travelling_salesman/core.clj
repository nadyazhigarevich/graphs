(ns directed.travelling-salesman.core
  (:require [clojure.set :as set]
            [directed.travelling-salesman.node :as n]
            [directed.travelling-salesman.route :refer [hamiltonian-cycle?]]
            [directed.weighted-graph :as wg]))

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
