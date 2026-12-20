(ns undirected.graph-representation-test
  (:require [clojure.test :refer :all]
            [directed.arc :refer [arc]]
            [directed.graph :as dg]
            [directed.route :as dr]
            [undirected.edge :refer [edge]]
            [undirected.graph :as g]
            [vertices :refer :all]))

(deftest edge-as-two-arcs-test
  (is (= #{(arc A B) (arc B A)}
         (dg/arcs (g/graph [A B] [A B]))))
  (is (= (dg/graph [A B C] [A B] [B A] [B C] [C B])
         (g/graph [A B C] [A B] [B C]))))

(deftest edges-from-arcs-test
  (let [gr (dg/graph [A B C] [A B] [B A] [B C] [C B])]
    (is (= #{(edge A B) (edge B C)} (g/edges gr)))
    (is (= 2 (g/edge-count gr)))
    (is (g/contains-edge? gr (edge C B)))))

(deftest directed-functions-on-undirected-graph-test
  (let [gr (g/graph [A B C D] [A B] [A C] [B C])]
    (is (dg/contains-arc? gr (arc A B)))
    (is (dg/contains-arc? gr (arc B A)))
    (is (= #{B C} (dg/neighbours gr A)))
    (is (= #{} (dg/neighbours gr D)))
    (is (dg/subgraph? (g/graph [A B] [A B]) gr))
    (is (dr/graph-contains-route? gr (dr/route C B A C)))
    (is (not (dr/graph-contains-route? gr (dr/route A D))))))

(deftest set-operations-keep-arcs-paired-test
  (let [g1 (g/graph [A B C] [A B] [B C])
        g2 (g/graph [B C D] [B C] [C D])]
    (is (= (g/graph [A B C D] [A B] [B C] [C D]) (g/union g1 g2)))
    (is (= (g/graph [B C] [B C]) (g/intersection g1 g2)))
    (is (= (g/graph [A B C] [A B]) (g/difference g1 g2)))
    (is (= #{(arc A B) (arc B A)}
           (dg/arcs (g/remove-edge g1 (edge C B)))))))
