(ns rechentafel.adjust
  "Formulas that follow a change to the sheets they refer to, as in Excel.

  A change is one of
    {:op :insert :axis :row :sheet \"Budget\" :at 3 :count 2}   ; before row index 3
    {:op :delete :axis :col :sheet \"Budget\" :at 1 :count 1}
    {:op :rename :sheet \"Budget\" :to \"Plan\"}
    {:op :remove :sheet \"Budget\"}
    {:op :move :sheet \"Budget\" :area [r0 c0 r1 c1] :to \"Plan\" :rows 4 :cols 0}
    {:op :drop-column :table \"Sales\" :column \"Region\"}
    {:op :rename-column :table \"Sales\" :column \"Region\" :to \"Area\"}

  Indices are zero-based and areas inclusive. `own` is the name of the sheet
  the formula is on, which its unqualified references mean. What a change
  takes away becomes #REF!. References to other workbooks stay, and those
  over several sheets (Jan:Dec!A1) change only with a new sheet name."
  (:require [clojure.string :as str]
            [rechentafel.parser :as parser]
            [rechentafel.unparse :as unparse]))

(def ^:private lost {:op :err :value :ref})

(defn- same-name? [a b] (and a b (= (str/lower-case a) (str/lower-case b))))

(defn interval
  "The indices from `a` to `z` after rows or columns were inserted or
  deleted, or nil when none are left."
  [[a z] {:keys [op at count]}]
  (let [a (long a) z (long z) at (long at) n (long count) end (+ at n)]
    (case op
      :insert [(if (>= a at) (+ a n) a) (if (>= z at) (+ z n) z)]
      :delete (when-not (and (>= a at) (< z end))
                [(cond (< a at) a (< a end) at :else (- a n))
                 (cond (< z at) z (< z end) (dec at) :else (- z n))]))))

(defn area
  "The area [r0 c0 r1 c1] on the changed sheet afterwards, or nil."
  [[r0 c0 r1 c1] {:keys [axis] :as change}]
  (if (= :row axis)
    (when-let [[a z] (interval [r0 r1] change)] [a c0 z c1])
    (when-let [[a z] (interval [c0 c1] change)] [r0 a r1 z])))

(defn- ends
  "Both ends of a range (or one reference twice) after an insertion or
  deletion, or nil."
  [left right {:keys [axis] :as change}]
  (let [k (if (= :row axis) :row :col)]
    (if (= (:whole left) (if (= :row axis) :col :row))
      [left right]
      (let [a (long (k left)) z (long (k right)) back? (> a z)]
        (when-let [[a z] (interval (if back? [z a] [a z]) change)]
          [(assoc left k (if back? z a)) (assoc right k (if back? a z))])))))

(defn- on-sheet? [ref own sheet]
  (and (not (:workbook ref)) (not (:last-sheet ref)) (same-name? (or (:sheet ref) own) sheet)))

(defn- change-refs
  "The two ends of a range after `change`, or nil when it is gone."
  [left right own {:keys [op sheet to] :as change}]
  (case op
    (:insert :delete) (if (on-sheet? left own sheet) (ends left right change) [left right])
    :rename (mapv (fn [ref]
                    (if (:workbook ref) ref
                        (cond-> ref
                          (same-name? (:sheet ref) sheet) (assoc :sheet to)
                          (same-name? (:last-sheet ref) sheet) (assoc :last-sheet to))))
                  [left right])
    :remove (when-not (on-sheet? left own sheet) [left right])
    :move (let [{[r0 c0 r1 c1] :area :keys [rows cols]} change
                inside? (fn [ref] (and (not (:whole ref)) (<= r0 (:row ref) r1) (<= c0 (:col ref) c1)))]
            (if (and (on-sheet? left own sheet) (inside? left) (inside? right))
              (mapv (fn [ref] (cond-> (-> ref (update :row + rows) (update :col + cols))
                                (or (:sheet ref) (not (same-name? own to))) (assoc :sheet to)))
                    [left right])
              [left right]))
    [left right]))

(defn- walk [f node]
  (cond
    (map? node) (or (f node) (reduce-kv (fn [m k v] (if (coll? v) (assoc m k (walk f v)) m)) node node))
    (vector? node) (mapv #(walk f %) node)
    (seq? node) (map #(walk f %) node)
    :else node))

(defn ast
  "The parsed formula `ast` of a cell on the sheet `own` after `change`."
  [ast own change]
  (walk (fn [{:keys [op left right] :as node}]
          (cond
            (= :ref op) (if-let [[ref] (change-refs node node own change)] ref lost)
            (and (= :range op) (= :ref (:op left) (:op right)))
            (if-let [[l r] (change-refs left right own change)] (assoc node :left l :right r) lost)
            (= :spill-ref op) (if-let [[ref] (change-refs (:anchor node) (:anchor node) own change)] (assoc node :anchor ref) lost)
            (and (= :table-ref op) (#{:drop-column :rename-column} (:op change)) (same-name? (:table node) (:table change)))
            (let [named? #(and (string? %) (same-name? (:column change) %))]
              (cond
                (not-any? #(some named? (vals (select-keys % [:name :from :to]))) (:specifiers node)) node
                (= :drop-column (:op change)) lost
                :else (update node :specifiers
                              (fn [items] (mapv #(reduce (fn [m k] (if (named? (k m)) (assoc m k (:to change)) m)) % [:name :from :to]) items)))))))
        ast))

(defn formula
  "The text of a formula, with or without `=`, after `change`. It stays
  exactly as written when the change does not touch it."
  [text own change]
  (let [[_ sign body] (re-matches #"(?s)(=?)(.*)" text)
        before (parser/parse body)
        after (ast before own change)]
    (if (= before after) text (str sign (unparse/unparse after)))))
