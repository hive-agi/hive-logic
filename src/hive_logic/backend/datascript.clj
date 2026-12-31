;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.backend.datascript
  "DataScript adapter for `hive-spi.kg.protocol/IKGStore`.

   The in-memory sibling of hive-datalevin and hive-datahike, which already
   implement the same protocol. It carries no reasoning: `hive-logic.reasoner`
   is engine-agnostic and runs over whichever store it is handed.

   DataScript is ephemeral, so `IPersistentKGStore` is deliberately not
   satisfied. `reset-conn!` and `close!` are no-ops that return the conn: there
   is nothing to reopen and nothing to release.

   Schema is INJECTED — this ns holds no domain schema of its own."
  (:require [datascript.core :as d]
            [hive-spi.kg.protocol :as kg]))

(defrecord DatascriptStore [conn]
  kg/IKGStore
  (ensure-conn! [_] conn)
  (transact! [_ tx-data] (d/transact! conn tx-data))
  (query [_ q] (d/q q @conn))
  (query [_ q inputs] (apply d/q q @conn inputs))
  (entity [_ eid] (d/entity @conn eid))
  (entid [_ lookup-ref] (d/entid @conn lookup-ref))
  (pull-entity [_ pattern eid] (d/pull @conn pattern eid))
  (eids-by-attr [_ attr] (map :e (d/datoms @conn :aevt attr)))
  (db-snapshot [_] @conn)
  (reset-conn! [_] conn)
  (close! [_] nil))

(defn create-store
  "A DataScript-backed IKGStore.

   opts:
     :base-schema   DataScript schema map, injected by the caller
     :extra-schema  per-store additions, merged over :base-schema"
  [& [{:keys [base-schema extra-schema]}]]
  (->DatascriptStore (d/create-conn (merge base-schema extra-schema))))
