;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.fact
  "Fact identity and provenance value objects.

   A fact is a plain map. Its identity is `fact-id` — a stable digest of the
   map's own content, so asserting the same fact twice is one fact with one
   provenance chain, whoever asserted it and whenever.

   Provenance is the record answering `IIntrospect/explain`: whether a fact was
   asserted or derived, by which rule, from which premises, when, and by whom.

   Pure — no IO. `now` is injected, never read from the ambient clock."
  (:require [malli.core :as m]))

(def Provenance
  "Why a fact exists.

   `:fact` is deliberately shape-agnostic: provenance explains a fact, it does
   not dictate what a fact looks like. A reasoner's facts are maps; a
   fixpoint's are positional vectors, and both explain themselves here.

   `:timestamp` is optional because a derivation is ordered by ROUND, not by a
   clock — a fixpoint has no wall time to stamp."
  [:map
   [:fact some?]
   [:source [:enum :asserted :derived]]
   [:rule-id {:optional true} [:maybe keyword?]]
   [:premises {:optional true} [:sequential string?]]
   [:timestamp {:optional true} some?]
   [:actor {:optional true} [:maybe string?]]])

(def id-attr
  "Attribute carrying a fact's derived identity. Declared unique in every
   backend schema so a re-assert upserts instead of duplicating."
  :fact/id)

(defn value-id
  "Content id for ANY fact value. A map is keyed order-independently; every
   other shape (a positional `[predicate & terms]` vector among them) hashes
   as itself."
  [v]
  (let [payload (if (map? v) (into (sorted-map) (dissoc v id-attr)) v)]
    (format "%08x" (hash payload))))

(defn fact-id
  "Content id of `fact`, ignoring any id it already carries."
  [fact]
  (value-id fact))

(defn with-id
  "`fact` carrying its derived `id-attr`."
  [fact]
  (assoc fact id-attr (fact-id fact)))

(defn provenance
  "Provenance for `fact` from `opts`.

   A nil `:timestamp` is OMITTED rather than recorded: absent time and a time
   of nil are different claims, and only one of them validates."
  [fact {:keys [source rule-id premises timestamp actor]
         :or {source :asserted}}]
  (cond-> {:fact fact :source source}
    (some? timestamp) (assoc :timestamp timestamp)
    rule-id (assoc :rule-id rule-id)
    (seq premises) (assoc :premises (vec premises))
    actor (assoc :actor actor)))

(defn valid-provenance?
  "True when `p` satisfies `Provenance`."
  [p]
  (m/validate Provenance p))

(defn validate-fact
  "Return `fact` when it satisfies `schema`, else throw ex-info naming the
   malli explanation. A nil schema validates everything."
  [schema fact]
  (if (or (nil? schema) (m/validate schema fact))
    fact
    (throw (ex-info "Fact failed schema validation"
                    {:fact fact :explain (m/explain schema fact)}))))
