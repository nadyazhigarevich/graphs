(ns directed.networks.cycle-test
  (:require [clojure.test :refer :all]
            [directed.arc :refer [arc]]
            [vertices :refer :all]
            [directed.networks.chain :refer [vertices arcs forward-arc? backward-arc?]])
  (:use [directed.networks.cycle]))

(deftest make-elementary-cycle-test
  (testing "Элементарный цикл"
    (let [chain (elementary-cycle [S A B S] [S A] [B A] [B S])]
      (is (= [S A B S] (vertices chain)) "Вершины цикла")
      (is (= #{(arc S A) (arc B A) (arc B S)} (arcs chain)) "Дуги цикла")
      (is (forward-arc? chain (arc S A)) "(S, A) - прямая дуга")
      (is (not (forward-arc? chain (arc B A))) "(B, A) - не прямая дуга")
      (is (forward-arc? chain (arc B S)) "(B, S) - прямая дуга")
      (is (not (backward-arc? chain (arc S A))) "(S, A) - не обратная дуга")
      (is (backward-arc? chain (arc B A)) "(B, A) - обратная дуга")
      (is (not (backward-arc? chain (arc B S))) "(B, S) - не обратная дуга")))
  (testing "Не цикл"
    (is (thrown? AssertionError (elementary-cycle [S A B T] [S A] [B A] [B T])))))
