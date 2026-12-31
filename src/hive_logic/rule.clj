;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.rule
  "Rules as data, and the core.logic bridge that evaluates them.

   A rule pairs an id with a goal constructor over a fact set. `defrule` builds
   one from a core.logic goal so unification does the premise matching, and the
   rule reports the premises it consumed alongside each fact it derives — which
   is what makes a derivation explainable rather than merely present.

   A registry is a VALUE, threaded as an argument. Registration validates, so a
   malformed rule fails where it is written rather than at fixpoint time."
  (:require [clojure.core.logic :as l]
            [hive-logic.schema :as schema]
            [malli.core :as m]))

(defn factso
  "Goal relating `q` to any member of `facts`."
  [facts q]
  (l/membero q (vec facts)))

(defn rule
  "A rule deriving `derives` via `goal`, `(fn [fact-set] -> [[fact premises]])`."
  ([id derives goal] (rule id derives goal nil))
  ([id derives goal doc]
   (schema/validate-rule!
    (cond-> {:rule/id id :rule/derives derives :rule/goal goal}
      doc (assoc :rule/doc doc)))))

(defmacro defrule
  "Define a rule whose body is a core.logic goal.

   `bindings` are fresh logic vars. The body must unify `out` with the derived
   fact and `premises` with the vector of facts it was read from. `facts` is
   bound to the seed set for use with `factso`."
  [name-sym derives docstring [facts out premises] bindings & body]
  `(def ~name-sym
     ~docstring
     (rule ~(keyword (str name-sym))
           ~derives
           (fn [fact-set#]
             (let [~facts fact-set#]
               (l/run* [pair#]
                       (l/fresh [~out ~premises ~@bindings]
                                ~@body
                                (l/== pair# [~out ~premises])))))
           ~docstring)))

(defn registry
  "A registry VALUE from `rules`, keyed by id. Validates each rule."
  [rules]
  (reduce (fn [acc r]
            (schema/validate-rule! r)
            (assoc acc (:rule/id r) r))
          {}
          rules))

(defn add
  "`reg` with `r` registered. Registration is a value transformation."
  [reg r]
  (schema/validate-rule! r)
  (assoc reg (:rule/id r) r))

(defn ids
  "The ids `reg` holds."
  [reg]
  (set (keys reg)))

(defn deriving
  "The rules in `reg` deriving predicate `pred`."
  [reg pred]
  (into [] (filter #(= pred (:rule/derives %))) (vals reg)))

(m/=> rule     [:=> [:cat :keyword :keyword fn? [:? [:maybe :string]]] schema/Rule])
(m/=> registry [:=> [:cat [:sequential schema/Rule]] schema/RuleSet])
(m/=> add      [:=> [:cat [:maybe :map] schema/Rule] schema/RuleSet])
(m/=> ids      [:=> [:cat [:maybe :map]] [:set :keyword]])
