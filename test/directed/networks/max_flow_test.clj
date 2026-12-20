(ns directed.networks.max-flow-test
  (:require [clojure.test :refer :all]
            [directed.arc :refer [arc arc-fn]]
            [directed.networks.capacity :refer [capacity-network feasible-flow?]]
            [directed.networks.chain :as c :refer [elementary-chain]]
            [directed.networks.flow :refer [flow-value add-flow]]
            [directed.networks.network :as n]
            [vertices :refer :all])
  (:use [directed.networks.max-flow]))

(deftest augmenting-arcs-test
  (let [net (capacity-network S T [S A B C T]
                              [S A 5] [S B 4] [S C 4]
                              [A T 2]
                              [B A 1] [B T 4]
                              [C B 1] [C T 5])
        flow (arc-fn [S B 1] [S C 1] [C B 1] [B T 2])]
    (is (feasible-flow? net flow) "Допустимый поток")
    (let [arcs (augmenting-arcs net #{S A} flow B)]
      (is (= #{[C (arc C B)] [T (arc B T)]}
             (set arcs))
          "Дуги"))))

(deftest backtrack-augmenting-chain-test
  (let [net (capacity-network S T [S A B C T]
                              [S A 5] [S B 4] [S C 4]
                              [A T 2]
                              [B A 1] [B T 4]
                              [C B 1] [C T 5])]
    (testing "S -> A <- B -> T"
      (let [marks {T (arc B T), B (arc B A), A (arc S A)}
            chain (backtrack-chain net marks)]
        (is (= (elementary-chain [S A B T] [S A] [B A] [B T])
               chain) "Элементарная цепь")))
    (testing "S -> B <- C -> T"
      (let [marks {T (arc C T), C (arc C B), B (arc S B)}
            chain (backtrack-chain net marks)]
        (is (= (elementary-chain [S B C T] [S B] [C B] [C T])
               chain) "Элементарная цепь")))
    (testing "S -> C -> T"
      (let [marks {T (arc C T), C (arc S C)}
            chain (backtrack-chain net marks)]
        (is (= (elementary-chain [S C T] [S C] [C T])
               chain) "Элементарная цепь")))))

(deftest find-augmenting-chain-test
  (let [net (capacity-network S T [S A B C T]
                              [S A 5] [S B 4] [S C 4]
                              [A T 2]
                              [B A 1] [B T 4]
                              [C B 1] [C T 5])]
    (testing "Нулевой поток"
      (let [flow (constantly 0)]
        (is (feasible-flow? net flow) "Допустимый поток")
        (is (= 0 (flow-value net flow)) "Мощность потока")
        (let [chain (find-augmenting-chain net flow)]
          (is (c/augmenting? net chain flow) "Увеличивающая цепь")
          (is (= 2 (c/augmenting-value net chain flow)) "Мощность потока вдоль цепи")
          (is (= #{(arc S A) (arc A T)} (c/arcs chain)) "Дуги цепи"))))
    (testing "Поток мощности 2"
      (let [flow (arc-fn [S A 2] [A T 2])]
        (is (feasible-flow? net flow) "Допустимый поток")
        (is (= 2 (flow-value net flow)) "Мощность потока")
        (let [chain (find-augmenting-chain net flow)]
          (is (c/augmenting? net chain flow) "Увеличивающая цепь")
          (is (= 4 (c/augmenting-value net chain flow)) "Мощность потока вдоль цепи")
          (is (= #{(arc S B) (arc B T)} (c/arcs chain)) "Дуги цепи"))))
    (testing "Другой поток мощности 2"
      (let [flow (arc-fn [S B 1] [S C 1] [C B 1] [B T 2])]
        (is (feasible-flow? net flow) "Допустимый поток")
        (is (= 2 (flow-value net flow)) "Мощность потока")
        (let [chain (find-augmenting-chain net flow)]
          (is (c/augmenting? net chain flow) "Увеличивающая цепь")
          (is (= 2 (c/augmenting-value net chain flow)) "Мощность потока вдоль цепи")
          (is (= #{(arc S A) (arc A T)} (c/arcs chain)) "Дуги цепи"))))
    (testing "Поток мощности 6"
      (let [flow (arc-fn [S A 2] [S B 4] [A T 2] [B T 4])]
        (is (feasible-flow? net flow) "Допустимый поток")
        (is (= 6 (flow-value net flow)) "Мощность потока")
        (let [chain (find-augmenting-chain net flow)]
          (is (c/augmenting? net chain flow) "Увеличивающая цепь")
          (is (= 4 (c/augmenting-value net chain flow)) "Мощность потока вдоль цепи")
          (is (= #{(arc S C) (arc C T)} (c/arcs chain)) "Дуги цепи"))))
    (testing "Поток мощности 10"
      (let [flow (arc-fn [S A 2] [S B 4] [S C 4] [A T 2] [B T 4] [C T 4])]
        (is (feasible-flow? net flow) "Допустимый поток")
        (is (= 10 (flow-value net flow)) "Мощность потока")
        (let [chain (find-augmenting-chain net flow)]
          (is (nil? chain) "Увеличивающая цепь не существует"))))))

(deftest find-max-flow-ford-fulkerson-test
  (testing "S -> T"
    (let [net (capacity-network S T [S T] [S T 18])
          flow (find-max-flow-ford-fulkerson net)]
      (is (feasible-flow? net flow) "Допустимый поток")
      (is (= 18 (flow-value net flow)) "Мощность потока")))
  (testing "T -> A -> S"
    (let [net (capacity-network S T [S A T] [A S 13] [T A 15])
          flow (find-max-flow-ford-fulkerson net)]
      (is (feasible-flow? net flow) "Допустимый поток")
      (is (= 0 (flow-value net flow)) "Мощность потока")))
  (testing "Пример"
    (let [net (capacity-network S T [S A B C T]
                                [S A 5] [S B 4] [S C 4]
                                [A T 2]
                                [B A 1] [B T 4]
                                [C B 1] [C T 5])
          expected-flow (arc-fn [S A 2] [S B 4] [S C 4] [A T 2] [B T 4] [C T 4])
          flow (find-max-flow-ford-fulkerson net)]
      (is (feasible-flow? net flow) "Допустимый поток")
      (is (= 10 (flow-value net flow)) "Мощность потока")
      (doseq [a (n/arcs net)]
        (is (= (expected-flow a) (flow a)))))))
