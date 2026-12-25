(ns rechentafel.adjust-test
  (:require [clojure.test :refer [deftest is testing]]
            [rechentafel.adjust :as adjust]))

(defn- on
  "Each formula on sheet Budget after `change`."
  [change formulas]
  (mapv #(adjust/formula % "Budget" change) formulas))

(deftest inserting
  (let [rows {:op :insert :axis :row :sheet "Budget" :at 2 :count 2}
        cols {:op :insert :axis :col :sheet "Budget" :at 1 :count 1}]
    (is (= ["=A2" "=A5" "=$A$5" "=SUM(A1:A6)" "=SUM(A5:A7)" "=SUM(A1:A2)"]
           (on rows ["=A2" "=A3" "=$A$3" "=SUM(A1:A4)" "=SUM(A3:A5)" "=SUM(A1:A2)"])))
    (is (= ["=A1+C1" "=SUM(C:D)" "=SUM(A:C)" "=SUM(3:4)" "=SUM($A1:C$9)"]
           (on cols ["=A1+B1" "=SUM(B:C)" "=SUM(A:B)" "=SUM(3:4)" "=SUM($A1:B$9)"])))
    (testing "only on the sheet it happened on"
      (is (= ["=Plan!A3" "=Budget!A5" "='budget'!A3:A4" "=[1]Budget!A3"]
             [(adjust/formula "=Plan!A3" "Budget" rows) (adjust/formula "=Budget!A3" "Plan" rows)
              (adjust/formula "='budget'!A3:A4" "Plan" (assoc rows :at 9)) (adjust/formula "=[1]Budget!A3" "Budget" rows)]))
      (is (= "=A3" (adjust/formula "=A3" "Plan" rows))))
    (testing "whole rows"
      (is (= ["=SUM(5:6)" "=SUM(1:6)"] (on rows ["=SUM(3:4)" "=SUM(1:4)"]))))))

(deftest deleting
  (let [rows {:op :delete :axis :row :sheet "Budget" :at 2 :count 2}]
    (is (= ["=A2" "=#REF!" "=A3" "=SUM(A1:A2)" "=SUM(A3:A4)" "=SUM(#REF!)" "=SUM(A1:A2)" "=IF(#REF!>1,\"A3\",B3)"]
           (on rows ["=A2" "=A3" "=A5" "=SUM(A1:A4)" "=SUM(A3:A6)" "=SUM(A3:A4)" "=SUM(A1:A3)" "=IF(A4>1,\"A3\",B5)"])))
    (is (= ["=LET(x,A3,x*2)" "=LAMBDA(x,x+#REF!)(1)" "=A3#"] (on rows ["=LET(x,A5,x*2)" "=LAMBDA(x,x+A3)(1)" "=A5#"])))))

(deftest untouched-formulas-keep-their-text
  (is (= ["= sum( A1 , B1 )" "a1 + 1"] (on {:op :insert :axis :row :sheet "Budget" :at 5 :count 1} ["= sum( A1 , B1 )" "a1 + 1"]))))

(deftest sheets
  (is (= ["='New plan'!A1+A1" "=SUM('New plan'!A1:B2)" "=SUM(Jan:'New plan'!A1)" "=\"Plan!A1\""]
         (on {:op :rename :sheet "Plan" :to "New plan"} ["=Plan!A1+A1" "=SUM(plan!A1:B2)" "=SUM(Jan:Plan!A1)" "=\"Plan!A1\""])))
  (is (= ["=#REF!+A1" "=SUM(#REF!)"] (on {:op :remove :sheet "Plan"} ["=Plan!A1+A1" "=SUM(Plan!A1:B2)"]))))

(deftest moving-cells
  (let [change {:op :move :sheet "Budget" :area [0 0 1 1] :to "Budget" :rows 4 :cols 2}]
    (is (= ["=C5" "=$D$6" "=SUM(C5:D6)" "=SUM(A1:A3)" "=C1"] (on change ["=A1" "=$B$2" "=SUM(A1:B2)" "=SUM(A1:A3)" "=C1"])))
    (is (= ["=Plan!A1"] (on (assoc change :to "Plan" :rows 0 :cols 0) ["=A1"])))
    (is (= "=Plan!A1" (adjust/formula "=Budget!A1" "Plan" (assoc change :to "Plan" :rows 0 :cols 0))))))

(deftest a-column-of-a-table
  (is (= ["=SUM(#REF!)" "=SUM(Sales[Amount])" "=SUM(Other[Region])"]
         (on {:op :drop-column :table "Sales" :column "Region"} ["=SUM(Sales[Region])" "=SUM(Sales[Amount])" "=SUM(Other[Region])"])))
  (is (= ["=SUM(Sales[Area])" "=SUM(Sales[Amount])"]
         (on {:op :rename-column :table "Sales" :column "Region" :to "Area"} ["=SUM(Sales[region])" "=SUM(Sales[Amount])"]))))

(deftest areas
  (is (= [2 0 7 3] (adjust/area [2 0 5 3] {:op :insert :axis :row :at 3 :count 2})))
  (is (= [0 0 0 3] (adjust/area [0 0 5 3] {:op :delete :axis :row :at 1 :count 9})))
  (is (nil? (adjust/area [2 1 5 2] {:op :delete :axis :col :at 0 :count 3}))))
