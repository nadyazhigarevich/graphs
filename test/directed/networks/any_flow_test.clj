(ns directed.networks.any-flow-test
  (:require [clojure.test :refer :all]
            [directed.arc :refer [arc-fn]]
            [directed.networks.capacity :refer [capacity-network feasible-flow?]]
            [directed.networks.flow :refer [flow-value]]
            [directed.networks.network :as n]
            [vertices :refer :all])
  (:use [directed.networks.any-flow]))

(deftest find-flow-ford-fulkerson-test
  (testing "S -> T"
    (let [net (capacity-network S T [S T] [S T 18])
          f (find-flow-ford-fulkerson net 8)]
      (is (feasible-flow? net f) "Допустимый поток")
      (is (= 8 (flow-value net f)) "Мощность потока")))
  (testing "T -> A -> S"
    (let [net (capacity-network S T [S A T] [A S 13] [T A 15])
          f (find-flow-ford-fulkerson net 10)]
      (is (nil? f) "Такого потока нет")))
  (testing "Пример"
    (let [net (capacity-network S T [S A B C T]
                                [S A 5] [S B 4] [S C 4]
                                [A T 2]
                                [B A 1] [B T 4]
                                [C B 1] [C T 5])]
      (testing "m = 9"
        (let [f (find-flow-ford-fulkerson net 9)]
          (is (feasible-flow? net f) "Допустимый поток")
          (is (= 9 (flow-value net f)) "Мощность потока")))
      (testing "m = 10"
        (let [f (find-flow-ford-fulkerson net 10)
              expected-flow (arc-fn [S A 2] [S B 4] [S C 4] [A T 2] [B T 4] [C T 4])]
          (is (feasible-flow? net f) "Допустимый поток")
          (is (= 10 (flow-value net f)) "Мощность потока")
          (doseq [a (n/arcs net)]
            (is (= (expected-flow a) (f a))))))
      (testing "m = 11"
        (let [f (find-flow-ford-fulkerson net 11)]
          (is (nil? f) "Такого потока нет"))))))
