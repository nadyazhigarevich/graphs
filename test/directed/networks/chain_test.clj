(ns directed.networks.chain-test
  (:require [clojure.test :refer :all]
            [directed.arc :refer [arc arc-fn]]
            [directed.networks.network :refer [network]]
            [directed.networks.capacity :refer [capacity-network feasible-flow?]]
            [directed.networks.flow :refer [add-flow flow? flow-value]]
            [vertices :refer :all])
  (:use [directed.networks.chain]))

(deftest make-elementary-chain-test
  (let [chain (elementary-chain [S A B T] [S A] [B A] [B T])]
    (is (= [S A B T] (vertices chain)) "Вершины цепи")
    (is (= #{(arc S A) (arc B A) (arc B T)} (arcs chain)) "Дуги цепи")
    (is (= S (start chain)) "Начало цепи")
    (is (= T (end chain)) "Конец цепи")
    (is (forward-arc? chain (arc S A)) "(S, A) - прямая дуга")
    (is (not (forward-arc? chain (arc B A))) "(B, A) - не прямая дуга")
    (is (forward-arc? chain (arc B T)) "(B, T) - прямая дуга")
    (is (not (backward-arc? chain (arc S A))) "(S, A) - не обратная дуга")
    (is (backward-arc? chain (arc B A)) "(B, A) - обратная дуга")
    (is (not (backward-arc? chain (arc B T))) "(B, T) - не обратная дуга")))

(deftest elementary-chain?-test
  (let [net (network S T [S A B T] [S A] [A B] [A T] [B A] [B T])]
    (testing "S -> A <- B -> T"
      (let [chain (elementary-chain [S A B T] [S A] [B A] [B T])]
        (is (elementary-chain? net chain) "Элементарная цепь")))
    (testing "A -> B -> T - Начало цепи не совпадает с источником"
      (let [chain (elementary-chain [A B T] [A B] [B T])]
        (is (not (elementary-chain? net chain)) "Не элементарная цепь")))
    (testing "S -> A -> B - Конец цепи не совпадает со стоком"
      (let [chain (elementary-chain [S A B] [S A] [A B])]
        (is (not (elementary-chain? net chain)) "Не элементарная цепь")))
    (testing "S -> F -> T - В цепи есть вершина, которой нет в сети"
      (let [chain (elementary-chain [S F T] [S F] [F T])]
        (is (not (elementary-chain? net chain)) "Не элементарная цепь")))
    (testing "S -> T - В цепи есть дуга, которой нет в сети"
      (let [chain (elementary-chain [S T] [S T])]
        (is (not (elementary-chain? net chain)) "Не элементарная цепь")))))

(deftest make-elementary-chain-flow-test
  (let [net (network S T [S A B T] [S A] [S T] [A B] [A T] [B A] [B T])
        chain (elementary-chain [S A B T] [S A] [B A] [B T])
        f (elementary-chain-flow 38 chain)]
    (is (flow? net f) "Элементарный поток действительно является потоком")
    (is (= 38 (flow-value net f)) "Мощность потока")
    (is (= 38 (f (arc S A))) "(S, A) - прямая дуга цепи")
    (is (= -38 (f (arc B A))) "(B, A) - обратная дуга цепи")
    (is (= 38 (f (arc B T))) "(B, T) - прямая дуга цепи")
    (is (= 0 (f (arc A B))) "Дуги (A, B) нет в цепи")
    (is (= 0 (f (arc S T))) "Дуги (S, T) нет в цепи")))

(deftest augmenting?-test
  (let [net (capacity-network S T [S A B T] [S A 2] [S B 3] [A B 1] [A T 4] [B T 5])
        f (arc-fn [S A 2] [S B 2] [A B 1] [A T 1] [B T 3])]
    (is (flow? net f) "Поток")
    (is (feasible-flow? net f) "Допустимый поток")
    (testing "S -> B <- A -> T"
      (let [chain (elementary-chain [S B A T] [S B] [A B] [A T])]
        (is (augmenting? net chain f) "Увеличивающая цепь")))))

(deftest augmenting-value-test
  (let [net (capacity-network S T [S A B T] [S A 7] [S B 5] [A B 10] [A T 7] [B T 5])
        f (arc-fn [S A 3] [S B 2] [A B 2] [A T 1] [B T 4])]
    (is (flow? net f) "Поток")
    (is (feasible-flow? net f) "Допустимый")
    (testing "S -> B <- A -> T"
      (let [chain (elementary-chain [S B A T] [S B] [A B] [A T])]
        (is (augmenting? net chain f) "Увеличивающая цепь")
        (let [value (augmenting-value net chain f)
              ef (elementary-chain-flow value chain)
              f' (add-flow f ef)]
          (is (= 2 value) "Увеличение мощности")
          (is (feasible-flow? net f') "Поток всё ещё допустимый")
          (is (= (flow-value net f') (+ (flow-value net f) value)) "Мощность потока увеличилась"))))))
