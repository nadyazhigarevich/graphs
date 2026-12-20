(ns directed.networks.min-cost-flow-test
  (:require [clojure.test :refer :all]
            [directed.arc :refer [arc]]
            [directed.networks.chain :refer [elementary-chain]]
            [directed.networks.flow :refer [flow-value]]
            [directed.networks.network :refer [arcs]]
            [directed.networks.unit-cost :refer [flow-cost route-unit-cost unit-cost-network]]
            [directed.route :refer [route]]
            [vertices :refer :all])
  (:use [directed.networks.min-cost-flow]))

(deftest find-negative-cost-cycle-test
  (testing "Циклов с отрицательной удельной стоимостью нет"
    (let [net (unit-cost-network S T [S T] [S T 10 3])]
      (is (nil? (find-negative-cost-cycle net)))))
  (testing "Цикл с отрицательной удельной стоимостью есть"
    (let [net (unit-cost-network S T [S T] [S T 10 3] [T S 10 -5])]
      (is (= (route S T S) (find-negative-cost-cycle net)) "Цикл")
      (is (= -2 (route-unit-cost net (route S T S))) "Удельная стоимость цикла"))))

(deftest find-min-cost-path-test
  (testing "Пути нет"
    (let [net (unit-cost-network S T [S A T] [S A 10 7])]
      (is (nil? (find-min-cost-path net)))))
  (testing "Один путь"
    (let [net (unit-cost-network S T [S T] [S T 10 7])]
      (is (= (route S T) (find-min-cost-path net)))))
  (testing "Два возможных пути"
    (let [net (unit-cost-network S T [S A T] [S A 10 2] [S T 10 7] [A T 10 3])]
      (is (= (route S A T) (find-min-cost-path net))))))

(deftest path->elementary-chain-test
  (let [net (unit-cost-network S T [S A B T] [S A 4 5] [S B 2 1] [A T 2 1] [B A 3 1] [B T 3 6])]
    (testing "Пути нет в сети"
      (let [path (route S T)]
        (is (thrown? AssertionError (path->elementary-chain net path)))))
    (testing "Путь есть в сети"
      (let [path (route S A B T)]
        (is (= (elementary-chain [S A B T] [S A] [B A] [B T])
               (path->elementary-chain net path)))))))

(deftest min-cost-flow-busaker-gowen-test
  (testing "В сети есть цикл с отрицательной удельной стоимостью"
    (let [net (unit-cost-network S T [S T] [S T 10 3] [T S 10 -5])]
      (is (some? (find-negative-cost-cycle net)))
      (is (thrown? AssertionError (find-min-cost-flow-busaker-gowen net 3)))))
  (testing "Пути нет"
    (let [net (unit-cost-network S T [S A B T] [S A 4 5] [B A 3 1] [B T 3 6])
          f (find-min-cost-flow-busaker-gowen net 3)]
      (is (nil? f))))
  (let [net (unit-cost-network S T [S A B T] [S A 4 5] [S B 2 1] [A T 2 1] [B A 3 1] [B T 3 6])]
    (testing "Мощность 2"
      (let [f (find-min-cost-flow-busaker-gowen net 2)]
        (is (= {(arc S A) 0, (arc S B) 2, (arc A T) 2, (arc B A) 2 (arc B T) 0}
               (into {} (map (fn [a] [a (f a)]) (arcs net)))) "Поток")
        (is (= 2 (flow-value net f)) "Мощность потока")
        (is (= 6 (flow-cost net f)) "Стоимость потока")))
    (testing "Мощность 3"
      (let [f (find-min-cost-flow-busaker-gowen net 3)]
        (is (= {(arc S A) 1, (arc S B) 2, (arc A T) 2, (arc B A) 1 (arc B T) 1}
               (into {} (map (fn [a] [a (f a)]) (arcs net)))) "Поток")
        (is (= 3 (flow-value net f)) "Мощность потока")
        (is (= 16 (flow-cost net f)) "Стоимость потока")))
    (testing "Мощность 4"
      (let [f (find-min-cost-flow-busaker-gowen net 4)]
        (is (= {(arc S A) 2, (arc S B) 2, (arc A T) 2, (arc B A) 0 (arc B T) 2}
               (into {} (map (fn [a] [a (f a)]) (arcs net)))) "Поток")
        (is (= 4 (flow-value net f)) "Мощность потока")
        (is (= 26 (flow-cost net f)) "Стоимость потока")))))
