;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.store
  "Backend selection for a reasoner, delegated to `hive-spi.kg.factory`.

   There is no registry here. Every backend a reasoner can run on is an
   `IKGStore`, so hive-spi's `backend->store` multimethod is the registry, and
   this namespace only contributes the in-memory DataScript method and wraps
   whatever store comes back in `hive-logic.reasoner`.

   That is the whole seam: Datalevin and Datahike are already registered by
   hive-spi and implemented by their own repos, so hive-logic inherits both
   without naming either."
  (:require [hive-dsl.result :as r]
            [hive-logic.reasoner :as reasoner]
            [hive-spi.kg.factory :as factory]
            [malli.core :as m]))

(def driver-syms
  "Backend keyword -> the `create-store` var its artifact must expose.
   Mirrors the symbols hive-spi resolves, so `available?` can answer without
   constructing anything."
  {:datascript 'hive-logic.backend.datascript/create-store
   :datalevin  'hive-datalevin.kg.store/create-store
   :datahike   'hive-datahike.kg.store/create-store})

(defmethod factory/backend->store :datascript [_ opts]
  (when-let [create-fn (factory/resolve-sym (:datascript driver-syms))]
    (create-fn opts)))

(defn available?
  "True when `backend`'s driver artifact resolves. Constructs nothing, so it is
   safe against a backend whose construction would open a database."
  [backend]
  (boolean (some-> (get driver-syms backend) factory/resolve-sym)))

(defn supported-backends
  "Backend keywords hive-spi has a method for. Registration does not imply the
   artifact is present — see `available?`."
  []
  (factory/supported-backends))

(defn available-backends
  "Backend keywords whose driver artifact resolves right now."
  []
  (into #{} (filter available?) (supported-backends)))

(defn- store-opts
  "`opts` as an IKGStore constructor expects it, with the reasoner's own
   `:fact/id` identity schema folded into the base."
  [opts]
  (assoc opts :base-schema (merge reasoner/base-schema
                                  (:base-schema opts)
                                  (:db-schema opts))))

(defn make-store!
  "The IKGStore for `backend`. Throws
   `:hive-logic.store/backend-unavailable` when hive-spi cannot construct one."
  ([backend] (make-store! backend {}))
  ([backend opts]
   (let [res (factory/make-store backend (store-opts opts))]
     (if (r/ok? res)
       (:ok res)
       (throw (ex-info "no store for backend"
                       {:error     :hive-logic.store/backend-unavailable
                        :backend   backend
                        :cause     (:error res)
                        :supported (supported-backends)
                        :available (available-backends)}))))))

(defn make-reasoner!
  "A reasoner for `backend`, over the IKGStore hive-spi constructs for it."
  ([backend] (make-reasoner! backend {}))
  ([backend opts] (reasoner/reasoner (make-store! backend opts) opts)))

(m/=> available?         [:=> [:cat :any] :boolean])
(m/=> supported-backends [:=> [:cat] [:set :keyword]])
(m/=> available-backends [:=> [:cat] [:set :keyword]])
