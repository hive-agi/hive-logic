;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.schema
  "Malli value objects for the derivation substrate.

   A FACT is a vector whose first element is a keyword predicate and whose tail
   are its terms. A RULE names the predicate it derives plus a goal constructor
   mapping a fact set to `[derived-fact premises]` pairs. A DERIVATION records
   which rule fired on which premises to yield one derived fact."
  (:require [malli.core :as m]))

(def Fact
  "A positional fact: a vector `[predicate & terms]` whose head is a QUALIFIED
   keyword, so predicates from different vocabularies cannot collide.

   Deliberately NOT `hive-contracts.workflow.facts/Fact`, and the difference is
   not laxness. That schema constrains its arguments to `GroundLiteral`
   (`[:or :keyword :string :boolean :int :double]`) and says why: \"a symbol
   would denote a variable, and the MVP is propositional (ground-only)\". Its
   narrowness is what buys the planner its variable-free guarantee.

   These facts are TERM-CARRYING. Their arguments are qualified names (symbols
   used as constants) and structured schemas — `[:fn/contract qn [:=> [:cat T0
   T1] R]]` — and the rules read those positionally. Encoding them as strings
   to satisfy GroundLiteral would delete the structure the derivation operates
   on, and widening GroundLiteral would break a guarantee that is not ours to
   spend.

   Two vocabularies, one head convention."
  [:and vector? [:cat :qualified-keyword [:* :any]]])

(def FactSet
  "An unordered set of facts."
  [:set Fact])

(def Rule
  "A derivation rule.

   `:rule/goal` is `(fn [fact-set] -> [[fact premises] ...])` and MUST be
   monotone: growing the input set never withdraws an output pair. The fixpoint
   driver relies on this for termination."
  [:map {:closed true}
   [:rule/id :keyword]
   [:rule/derives :keyword]
   [:rule/doc {:optional true} :string]
   [:rule/goal fn?]])

(def RuleSet
  "Rules keyed by `:rule/id`."
  [:map-of :keyword Rule])

(def Derivation
  "Why one derived fact exists."
  [:map {:closed true}
   [:derivation/fact Fact]
   [:derivation/rule-id :keyword]
   [:derivation/premises [:sequential Fact]]
   [:derivation/round [:int {:min 1}]]])

(def Fixpoint
  "The outcome of running a rule set to fixpoint over a seed fact set."
  [:map {:closed true}
   [:fixpoint/facts FactSet]
   [:fixpoint/seed FactSet]
   [:fixpoint/derived FactSet]
   [:fixpoint/derivations [:map-of Fact [:sequential Derivation]]]
   [:fixpoint/rounds [:int {:min 0}]]])

(def fact-valid?
  "Total predicate over `Fact`."
  (m/validator Fact))

(def rule-valid?
  "Total predicate over `Rule`."
  (m/validator Rule))

(defn validate-rule!
  "Return `rule`, or throw when it does not conform to `Rule`."
  [rule]
  (if (rule-valid? rule)
    rule
    (throw (ex-info "invalid rule"
                    {:error   :hive-logic.schema/invalid-rule
                     :explain (m/explain Rule rule)}))))

(m/=> validate-rule! [:=> [:cat :any] Rule])
