;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.core
  "Backend-agnostic Datalog reasoning with materialized views.

   `create-reasoner` selects a backend and returns a value satisfying
   IReasoner, IMaterializedView and IIntrospect. Every other fn here is a thin
   convenience over those protocols — call the protocol directly whenever the
   convenience does not fit.

   Backends:
     :datascript (default) — in-memory, `hive-logic.backend.datascript`
     :datalevin            — not implemented; `create-reasoner` says so rather
                             than returning a half-working reasoner

   A fact is a plain map; its identity is derived from its content
   (`hive-logic.fact/fact-id`), so asserting the same fact twice upserts."
  (:require [hive-logic.protocols :as proto]
            [hive-logic.store :as store]))

(def default-backend :datascript)

(defn create-reasoner
  "Create a reasoner instance.

   Options:
     :backend    :datascript (default), :datalevin or :datahike
     :schema     malli schema every asserted fact must satisfy (nil = any)
     :db-schema  extra store schema merged over the backend's base
     :clock      zero-arg fn supplying provenance timestamps
     :uri        connection URI, for backends that need one

   Returns a reasoner implementing IReasoner, IMaterializedView and
   IIntrospect. The driver artifact is resolved from the classpath at call
   time; an absent one throws :hive-logic.store/backend-unavailable carrying
   the supported and available backend sets."
  [opts]
  (store/make-reasoner! (get opts :backend default-backend) opts))

(defn assert-fact!
  "Assert one fact with provenance. `:source` defaults to :asserted; pass
   :derived together with :rule-id and :premises (fact-ids) for a fact a rule
   produced. Returns {:asserted [id] :version n}."
  [reasoner fact & {:keys [source rule-id premises actor]
                    :or {source :asserted}}]
  (proto/assert-facts reasoner [fact] {:source source
                                       :rule-id rule-id
                                       :premises premises
                                       :actor actor}))

(defn assert-facts!
  "Assert many facts under one provenance. Returns {:asserted [id...]
   :version n}."
  [reasoner facts & {:as opts}]
  (proto/assert-facts reasoner facts (or opts {})))

(defn retract-fact!
  "Retract one fact, by fact map or by fact-id. Returns {:retracted [id]
   :version n}; :retracted is empty when the fact was not present."
  [reasoner fact]
  (proto/retract-facts reasoner [fact] {}))

(defn query
  "Execute a Datalog query.

   With no options returns the raw result set. `:explain? true` wraps it as
   {:results r :provenance {fact-id -> Provenance}}; `:trace? true` returns the
   full derivation tree via IIntrospect/trace."
  [reasoner q & {:keys [explain? trace?]}]
  (cond
    trace? (proto/trace reasoner q)
    explain? (let [rows (proto/query-raw reasoner q)]
               {:results rows
                :provenance (into {}
                                  (keep (fn [id]
                                          (when-let [p (proto/explain reasoner id)]
                                            [id p])))
                                  (distinct (mapcat #(filter string? %) rows)))})
    :else (proto/query-raw reasoner q)))

(defn materialize-view!
  "Create `view-name` over `q` and refresh it. Returns the refreshed view."
  [reasoner view-name q]
  (proto/create-view reasoner view-name q))

(defn refresh-view!
  "Refresh `view-name`. Returns the view; `:refreshed?` is false when the
   database has not moved since the last refresh."
  [reasoner view-name]
  (proto/refresh-view reasoner view-name))

(defn explain
  "Provenance of `fact` (a fact map or a fact-id), or nil."
  [reasoner fact]
  (proto/explain reasoner fact))

(defn diff
  "Fact-ids added and retracted between versions `v1` and `v2`."
  [reasoner v1 v2]
  (proto/diff reasoner v1 v2))
