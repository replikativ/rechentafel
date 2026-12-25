(ns rechentafel.trials-test
  "Calculating a workbook many times: the same results as setting the cells and recalculating."
  (:require [clojure.test :refer [deftest is testing]]
            [rechentafel.address :as addr]
            [rechentafel.cell :as cell]
            [rechentafel.eval :as e]))

(defn- id ([ref] (id 0 ref)) ([sheet ref] (let [{:keys [row col]} (addr/parse-a1 ref)] (cell/pack sheet row col))))
(defn- book [sheets & cells]
  (e/recalc (reduce (fn [wb [[s ref] x]] (e/set-cell wb (id s ref) x)) (e/empty-workbook sheets) (partition 2 cells))))
(defn- slow [wb inputs outputs values]
  (let [wb (e/recalc (reduce (fn [wb [i v]] (e/set-cell wb i v)) wb (map vector inputs values)))] (mapv #(e/get-cell wb %) outputs)))
(defn- agree [direct? wb inputs outputs all-values]
  (let [run (e/trials wb inputs outputs)]
    (is (= direct? (:direct? (meta run))))
    (doseq [values all-values] (is (= (slow wb inputs outputs values) (run values 1)) (str values)))))

(deftest between-inputs-and-outputs
  (let [wb (book ["In" "Plan" "Rates"]
                 [0 "A1"] 2 [0 "A2"] 100 [0 "A3"] 7
                 [2 "A1"] 1 [2 "B1"] 0.1 [2 "A2"] 2 [2 "B2"] 0.2 [2 "A3"] 3 [2 "B3"] 0.3
                 [1 "A1"] "=In!A1*In!A2" [1 "A2"] "=A1*(1-VLOOKUP(In!A1,Rates!A1:B3,2,FALSE))" [1 "A3"] "=SUM(A:A)-SUM(A1:A2)-A3*0"
                 [1 "B1"] "=SUM(A1:A2)" [1 "B2"] "=IF(B1>250,\"much\",IF(B1<0,1/0,B1))" [1 "C1"] "=In!A3*2" [1 "D1"] "=AVERAGE(In!A1:A3)")
        inputs [(id 0 "A1") (id 0 "A2")] outputs (mapv #(id 1 %) ["A2" "B1" "B2" "C1" "D1"])]
    (agree true wb inputs outputs [[1 100] [2 100] [3 500] [3 -5] [9 1]])
    (testing "an output that depends on nothing, and an input itself"
      (is (= [{:t :num :v 14.0} {:t :num :v 5.0}] (map #(update % :v double) ((e/trials wb inputs [(id 1 "C1") (id 0 "A1")]) [5 6] 1)))))
    (testing "the workbook itself stays"
      (is (= 200.0 (double (:v (e/get-cell wb (id 1 "A1")))))))))

(deftest what-takes-the-long-way
  (testing "references built at run time"
    (agree false (book ["S"] [0 "A1"] 1 [0 "A2"] 5 [0 "A3"] 6 [0 "B1"] "=INDIRECT(\"A\"&(A1+1))" [0 "B2"] "=B1*2") [(id "A1")] [(id "B2")] [[1] [2]]))
  (testing "a formula that spills"
    (agree false (book ["S"] [0 "A1"] 3 [0 "B1"] "=SEQUENCE(A1)" [0 "C1"] "=SUM(B1#)") [(id "A1")] [(id "C1")] [[1] [4] [2]]))
  (testing "a formula that starts to spill"
    (agree true (book ["S"] [0 "A1"] 1 [0 "B1"] "=IF(A1>1,SEQUENCE(A1),5)" [0 "C1"] "=SUM(B1:B9)") [(id "A1")] [(id "C1")] [[1] [4] [2]])))

(deftest legacy-formulas
  (let [wb (e/recalc (reduce (fn [wb [ref f]] (e/set-legacy-formula wb (id ref) f))
                             (reduce (fn [wb [ref v]] (e/set-cell wb (id ref) v)) (e/empty-workbook ["S"]) {"A1" 3 "A2" 4 "A3" 5})
                             [["B2" "=A1:A3*2"] ["C1" "=SUM(A1:A3)+B2"] ["D9" "=A1:A3"]]))]
    (agree true wb [(id "A2")] (mapv id ["B2" "C1" "D9"]) [[1] [40]])))

(deftest random-numbers
  (let [wb (book ["S"] [0 "A1"] 1 [0 "B1"] "=A1+RAND()") run (e/trials wb [(id "A1")] [(id "B1")]) at #(:v (first (run [%1] %2)))]
    (is (= (at 1 5) (at 1 5)))
    (is (not= (at 1 5) (at 1 6)))
    (is (< 1 (at 1 5) 2))))
