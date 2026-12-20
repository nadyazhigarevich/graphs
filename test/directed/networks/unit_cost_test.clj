(ns directed.networks.unit-cost-test
  (:require [clojure.test :refer :all]
            [directed.arc :refer [arc arc-fn]]
            [directed.networks.capacity :refer [arc-capacity capacity feasible-flow?]]
            [directed.networks.network :as n :refer [network]]
            [directed.route :refer [route]]
            [vertices :refer :all])
  (:use [directed.networks.unit-cost]))

(deftest make-unit-cost-network-test
  (testing "Удельная стоимость задана функцией"
    (let [net (make-unit-cost-network (network S T [S A T] [S A] [S T] [A T]) (constantly 42))]
      (is (= {(arc S A) 42, (arc S T) 42, (arc A T) 42} (unit-cost net)) "Удельная стоимость")
      (is (= 42 (arc-unit-cost net (arc S A))) "Удельная стоимость дуги"))))

(deftest unit-cost-network-test
  (let [net (unit-cost-network S T [S A B T] [S A 10 3] [A B 15 0] [B T 20 -2])]
    (is (= S (n/source net)) "Источник")
    (is (= T (n/target net)) "Сток")
    (is (= #{A B} (n/internal-vertices net)) "Внутренние вершины")
    (is (= #{A B S T} (n/vertices net)) "Вершины")
    (is (= #{(arc S A) (arc A B) (arc B T)} (n/arcs net)) "Дуги")
    (is (= {(arc S A) 10, (arc A B) 15, (arc B T) 20} (capacity net)) "Пропускная способность")
    (is (= {(arc S A) 3, (arc A B) 0, (arc B T) -2} (unit-cost net)) "Удельная стоимость")
    (is (= 15 (arc-capacity net (arc A B))) "Пропускная способность дуги")
    (is (= -2 (arc-unit-cost net (arc B T))) "Удельная стоимость дуги")))

(deftest flow-cost-test
  (let [net (unit-cost-network S T [S A B T] [S A 10 3] [S B 10 4] [A B 15 0] [B T 20 -2])
        f (arc-fn [S A 10] [S B 5] [A B 10] [B T 15])]
    (is (feasible-flow? net f) "Допустимый поток")
    (is (= (+ 30 20 0 -30) (flow-cost net f)) "Стоимость потока")))

(deftest route-unit-cost-test
  (let [net (unit-cost-network S T [S A B T] [S A 10 3] [S B 10 4] [A B 15 0] [B T 20 -2])]
    (is (= (+ 3 0 -2) (route-unit-cost net (route S A B T))) "S A B T")
    (is (= (+ 4 -2) (route-unit-cost net (route S B T))) "S B T")))

(deftest residual-network-test
  (let [net (unit-cost-network S T [S A B T] [S A 10 3] [S B 10 4] [A B 15 0] [A T 30 7] [B T 20 -2])]
    (testing "Положительный поток"
      (let [f (arc-fn [S A 10] [S B 5] [A B 10] [B T 15])]
        (is (feasible-flow? net f) "Допустимый поток")
        (let [residual (residual-network net f)]
          (is (= (n/vertices net) (n/vertices residual)) "Вершины")
          (is (= (n/source net) (n/source residual)) "Источник")
          (is (= (n/target net) (n/target residual)) "Сток")
          (is (= #{(arc A S) (arc S B) (arc B S) (arc A B) (arc A T) (arc B A) (arc B T) (arc T B)}
                 (n/arcs residual))
              "Дуги")
          (is (= {(arc A S) 10,
                  (arc S B) 5, (arc B S) 5,
                  (arc A B) 5, (arc B A) 10,
                  (arc A T) 30,
                  (arc B T) 5, (arc T B) 15}
                 (capacity residual))
              "Пропускная способность")
          (is (= {(arc A S) -3,
                  (arc S B) 4, (arc B S) -4,
                  (arc A B) 0, (arc B A) 0,
                  (arc A T) 7,
                  (arc B T) -2, (arc T B) 2}
                 (unit-cost residual))
              "Удельная стоимость"))))
    (testing "Нулевой поток"
      (let [f (constantly 0)
            residual (residual-network net f)]
        (is (= net residual) "Совпадает с исходной сетью")))))
