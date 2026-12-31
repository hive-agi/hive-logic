;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.fixpoint-test
  "The derivation engine, and its bridge onto the shared IIntrospect surface."
  (:require [clojure.core.logic :as l]
            [clojure.test :refer [deftest is testing]]
            [hive-logic.fact :as fact]
            [hive-logic.fixpoint :as fp]
            [hive-logic.protocols :as proto]
            [hive-logic.rule :as rule]))

(def ^:private ancestor
  (rule/rule
   :kin/ancestor :kin/ancestor
   (fn [facts]
     (l/run* [pair]
       (l/fresh [a b c p q out]
         (l/== p [:kin/parent a b])
         (rule/factso facts p)
         (l/== q [:kin/ancestor b c])
         (rule/factso facts q)
         (l/== out [:kin/ancestor a c])
         (l/== pair [out [p q]]))))
   "Transitivity of ancestry."))

(def ^:private base
  (rule/rule
   :base :kin/ancestor
   (fn [facts]
     (l/run* [pair]
       (l/fresh [a b p out]
         (l/== p [:kin/parent a b])
         (rule/factso facts p)
         (l/== out [:kin/ancestor a b])
         (l/== pair [out [p]]))))
   "A parent is an ancestor."))

(def ^:private rules (rule/registry [base ancestor]))
(def ^:private seed #{[:kin/parent :ana :bo] [:kin/parent :bo :cy] [:kin/parent :cy :di]})

(deftest reaches-a-fixpoint-and-derives-the-closure
  (let [fx (fp/run rules seed)]
    (is (= #{[:kin/ancestor :ana :bo] [:kin/ancestor :bo :cy] [:kin/ancestor :cy :di]
             [:kin/ancestor :ana :cy] [:kin/ancestor :bo :di] [:kin/ancestor :ana :di]}
           (fp/facts-of fx :kin/ancestor)))
    (is (= seed (:fixpoint/seed fx)))
    (is (pos? (:fixpoint/rounds fx)))))

(deftest derivation-is-computed-not-supplied
  (let [fx (fp/run rules seed)
        f  [:kin/ancestor :ana :di]]
    (is (fp/derived? fx f))
    (is (false? (fp/seed? fx f)))
    (testing "every premise is a fact the fixpoint actually held"
      (doseq [d (fp/explain fx f)
              p (:derivation/premises d)]
        (is (contains? (:fixpoint/facts fx) p))))
    (testing "the trace bottoms out in asserted facts"
      (let [leaves (fn leaves [t]
                     (if (= :derived (:source t))
                       (mapcat leaves (mapcat :premises (:via t)))
                       [t]))]
        (is (every? #(= :asserted (:source %)) (leaves (fp/trace fx f))))))))

(deftest a-non-monotone-rule-fails-loudly
  (testing "max-rounds throws rather than looping"
    (let [grow (rule/rule
                :grow :num/n
                (fn [facts]
                  (l/run* [pair]
                    (l/fresh [n f out]
                      (l/== f [:num/n n])
                      (rule/factso facts f)
                      (l/project [n] (l/== out [:num/n (inc n)]))
                      (l/== pair [out [f]]))))
                "Unbounded successor.")
          e (try (fp/run (rule/registry [grow]) #{[:num/n 0]} {:max-rounds 5})
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :hive-logic.fixpoint/no-convergence (:error (ex-data e)))))))

(deftest the-fixpoint-explains-itself-through-iintrospect
  (let [fx (fp/run rules seed)
        in (fp/->introspect fx)]
    (testing "one provenance vocabulary, shared with the reasoner"
      (let [p (proto/explain in [:kin/ancestor :ana :di])]
        (is (= :derived (:source p)))
        (is (= :kin/ancestor (:rule-id p)))
        (is (every? string? (:premises p)))
        (is (fact/valid-provenance? p))))
    (testing "a seed fact reads as asserted"
      (let [p (proto/explain in [:kin/parent :ana :bo])]
        (is (= :asserted (:source p)))
        (is (fact/valid-provenance? p))))
    (testing "premises are content ids resolvable back to facts"
      (let [p   (proto/explain in [:kin/ancestor :ana :di])
            ids (into #{} (map fact/value-id) (:fixpoint/facts fx))]
        (is (every? ids (:premises p)))))
    (testing "trace over a predicate returns every fact under it"
      (is (= 6 (count (:results (proto/trace in :kin/ancestor))))))
    (testing "diff reports additions only -- a monotone fixpoint never retracts"
      (let [d (proto/diff in 0 (:fixpoint/rounds fx))]
        (is (empty? (:retracted d)))
        (is (seq (:added d)))))))
