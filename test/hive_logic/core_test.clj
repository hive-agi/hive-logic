;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.core-test
  "Contract tests for the reasoner: identity by content, provenance on every
   fact, views that skip an unchanged database, and a diff over versions.

   The clock is INJECTED in every test, so timestamps are asserted values
   rather than whatever the wall clock happened to say."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-logic.core :as logic]
            [hive-logic.fact :as fact]
            [hive-logic.protocols :as proto]))

(defn- reasoner
  "A reasoner whose clock returns successive integers, so provenance
   timestamps are deterministic."
  ([] (reasoner nil))
  ([schema]
   (let [tick (atom 0)]
     (logic/create-reasoner {:backend :datascript
                             :schema schema
                             :clock #(swap! tick inc)}))))

(def ^:private all-names
  '[:find ?id ?name :where [?e :fact/id ?id] [?e :person/name ?name]])

;; =============================================================================
;; fact identity
;; =============================================================================

(deftest fact-id-is-content-addressed
  (testing "key order does not change identity"
    (is (= (fact/fact-id {:a 1 :b 2}) (fact/fact-id {:b 2 :a 1}))))
  (testing "any content difference does"
    (is (not= (fact/fact-id {:a 1}) (fact/fact-id {:a 2}))))
  (testing "an id already present is ignored when deriving the id"
    (is (= (fact/fact-id {:a 1})
           (fact/fact-id (assoc {:a 1} fact/id-attr "stale"))))))

;; =============================================================================
;; IReasoner
;; =============================================================================

(deftest assert-then-query
  (let [r (reasoner)]
    (logic/assert-fact! r {:person/name "ada"})
    (logic/assert-fact! r {:person/name "alan"})
    (is (= #{"ada" "alan"} (set (map second (logic/query r all-names)))))))

(deftest asserting-the-same-fact-twice-upserts
  (let [r (reasoner)]
    (logic/assert-fact! r {:person/name "ada"})
    (logic/assert-fact! r {:person/name "ada"})
    (testing "one fact, not two"
      (is (= 1 (count (logic/query r all-names)))))))

(deftest retract-removes-the-fact
  (let [r (reasoner)
        f {:person/name "ada"}]
    (logic/assert-fact! r f)
    (let [{:keys [retracted]} (logic/retract-fact! r f)]
      (is (= [(fact/fact-id f)] retracted))
      (is (empty? (logic/query r all-names)))))

  (testing "retracting an absent fact reports nothing retracted, and does not throw"
    (let [r (reasoner)]
      (is (= [] (:retracted (logic/retract-fact! r {:person/name "nobody"})))))))

(deftest schema-rejects-a-malformed-fact
  (let [r (reasoner [:map [:person/name string?]])]
    (is (thrown? clojure.lang.ExceptionInfo
                 (logic/assert-fact! r {:person/name 42})))
    (testing "a valid fact still lands"
      (logic/assert-fact! r {:person/name "ada"})
      (is (= 1 (count (logic/query r all-names)))))))

;; =============================================================================
;; IIntrospect — explain / trace / diff
;; =============================================================================

(deftest explain-answers-why-a-fact-exists
  (let [r (reasoner)
        f {:person/name "ada"}]
    (logic/assert-fact! r f)
    (let [p (logic/explain r f)]
      (testing "an asserted fact carries source, timestamp and the fact itself"
        (is (= :asserted (:source p)))
        (is (= f (:fact p)))
        (is (= 1 (:timestamp p)))
        (is (fact/valid-provenance? p))))

    (testing "a derived fact carries its rule and premises"
      (let [premise (fact/fact-id f)]
        (logic/assert-fact! r {:person/name "ada-jr"}
                            :source :derived :rule-id :child-of
                            :premises [premise] :actor "reasoner")
        (let [p (logic/explain r {:person/name "ada-jr"})]
          (is (= :derived (:source p)))
          (is (= :child-of (:rule-id p)))
          (is (= [premise] (:premises p)))
          (is (= "reasoner" (:actor p))))))

    (testing "an unknown fact has no provenance"
      (is (nil? (logic/explain r {:person/name "never-asserted"}))))))

(deftest trace-walks-the-derivation-chain
  (let [r (reasoner)
        root {:person/name "ada"}]
    (logic/assert-fact! r root)
    (logic/assert-fact! r {:person/name "ada-jr"}
                        :source :derived :rule-id :child-of
                        :premises [(fact/fact-id root)])
    (let [{:keys [results]} (logic/query r all-names :trace? true)
          derived (first (filter #(= :derived (get-in % [:derivation :source])) results))]
      (testing "the derived row names its rule and links to the premise fact"
        (is (= :child-of (get-in derived [:derivation :rule])))
        (is (= [root] (mapv :fact (get-in derived [:derivation :children]))))))))

(deftest diff-reports-net-change-between-versions
  (let [r (reasoner)
        a {:person/name "ada"}
        b {:person/name "alan"}]
    (logic/assert-fact! r a)                    ;; v1
    (logic/assert-fact! r b)                    ;; v2
    (logic/retract-fact! r a)                   ;; v3
    (testing "v0..v3 nets out the fact that was added and then retracted"
      (let [{:keys [added retracted]} (logic/diff r 0 3)]
        (is (= [(fact/fact-id b)] added))
        (is (= [] retracted))))

    (testing "v1..v2 sees only the second assert"
      (is (= [(fact/fact-id b)] (:added (logic/diff r 1 2)))))

    (testing "version order does not matter"
      (is (= (logic/diff r 1 3) (logic/diff r 3 1))))))

;; =============================================================================
;; IMaterializedView
;; =============================================================================

(deftest views-materialize-and-skip-an-unchanged-db
  (let [r (reasoner)]
    (logic/assert-fact! r {:person/name "ada"})
    (let [v (logic/materialize-view! r :people all-names)]
      (testing "creating a view runs the query"
        (is (true? (:refreshed? v)))
        (is (= 1 (count (:results v))))))

    (testing "refreshing an unmoved database does NOT re-run the query"
      (is (false? (:refreshed? (logic/refresh-view! r :people)))))

    (testing "a new fact moves the basis and the view picks it up"
      (logic/assert-fact! r {:person/name "alan"})
      (let [v (logic/refresh-view! r :people)]
        (is (true? (:refreshed? v)))
        (is (= 2 (count (:results v))))))

    (testing "views are listed and dropped by name"
      (is (= [:people] (proto/list-views r)))
      (proto/drop-view r :people)
      (is (= [] (proto/list-views r))))

    (testing "refreshing an unknown view is an error, not a silent nil"
      (is (thrown? clojure.lang.ExceptionInfo (logic/refresh-view! r :no-such-view))))))

;; =============================================================================
;; backend selection
;; =============================================================================

(deftest backend-selection-is-explicit-about-what-is-missing
  (testing ":datascript is the default"
    (is (some? (logic/create-reasoner {}))))
  (testing ":datalevin says it is unimplemented rather than half-working"
    (is (thrown? clojure.lang.ExceptionInfo
                 (logic/create-reasoner {:backend :datalevin}))))
  (testing "an unknown backend is refused"
    (is (thrown? clojure.lang.ExceptionInfo
                 (logic/create-reasoner {:backend :sqlite})))))
