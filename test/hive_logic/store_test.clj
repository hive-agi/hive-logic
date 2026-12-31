;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.store-test
  "Backend selection. The registry is hive-spi's; this namespace only
   contributes the in-memory method and wraps the result in a reasoner."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-logic.protocols :as proto]
            [hive-logic.store :as store]
            [hive-spi.kg.factory :as factory]
            [hive-spi.kg.protocol :as kg]
            [hive-logic.reasoner :as reasoner]))

(deftest the-registry-is-hive-spis
  (testing "our datascript method is registered into hive-spi's multimethod"
    (is (contains? (factory/supported-backends) :datascript))
    (is (= (factory/supported-backends) (store/supported-backends))))
  (testing "datalevin and datahike come from hive-spi, not from us"
    (is (contains? (store/supported-backends) :datalevin))
    (is (contains? (store/supported-backends) :datahike))))

(deftest registration-and-availability-are-different-facts
  (testing "availability reflects the classpath and constructs nothing"
    (is (true? (store/available? :datascript)))
    (is (false? (store/available? :not-a-backend)))
    (is (contains? (store/available-backends) :datascript)))
  (testing "a registered backend whose artifact is absent is not available"
    (is (contains? (store/supported-backends) :datalevin))
    (is (false? (store/available? :datalevin)))))

(deftest an-absent-backend-throws-naming-what-is-there
  (let [e (try (store/make-reasoner! :not-a-backend) (catch clojure.lang.ExceptionInfo e e))
        d (ex-data e)]
    (is (= :hive-logic.store/backend-unavailable (:error d)))
    (is (= :not-a-backend (:backend d)))
    (is (contains? (:supported d) :datascript))
    (is (contains? (:available d) :datascript))))

(deftest the-datascript-backend-is-an-ikgstore
  (testing "it satisfies hive-spi's storage protocol, carrying no reasoning"
    (let [s (store/make-store! :datascript {})]
      (is (kg/kg-store? s))
      (is (some? (kg/db-snapshot s)))))
  (testing "it is ephemeral, so it does not claim persistence"
    (is (false? (kg/persistent-store? (store/make-store! :datascript {}))))))

(deftest one-reasoner-runs-over-any-store
  (testing "the reasoner is built from a store, not from an engine"
    (let [s (store/make-store! :datascript {})
          r (store/make-reasoner! :datascript {})]
      (is (kg/kg-store? s))
      (is (satisfies? proto/IReasoner r))
      (is (satisfies? proto/IMaterializedView r))
      (is (satisfies? proto/IIntrospect r))))
  (testing "a non-store is refused rather than reflected on"
    (let [e (try (reasoner/reasoner {:not "a store"} {})
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :hive-logic.reasoner/not-a-store (:error (ex-data e)))))))
