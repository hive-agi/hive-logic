;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.reasoner
  "A reasoner over ANY `hive-spi.kg.protocol/IKGStore`.

   There is one reasoner, not one per engine. Everything it needs from a store
   is in IKGStore — transact, query, resolve a lookup ref, take a snapshot — so
   DataScript, Datalevin and Datahike are the same code path and a new backend
   is an IKGStore implementation rather than a reasoner rewrite.

   Three pieces of state in one atom so a reader sees a consistent snapshot:
     :provenance  fact-id -> Provenance
     :views       view-name -> {:query :results :basis :refreshed-at}
     :history     vector of {:version :added :retracted :timestamp}

   A view's basis is the store SNAPSHOT VALUE, compared by identity. An
   immutable snapshot is identical until something transacts, so an equal-sized
   add and retract inside one refresh window invalidates correctly — a datom
   COUNT does not.

   `clock` is injected; this ns never reads the ambient time."
  (:require [hive-logic.fact :as fact]
            [hive-logic.protocols :as proto]
            [hive-spi.kg.protocol :as kg]
            [malli.core :as m]))

(def base-schema
  "Schema every reasoner store carries. `:fact/id` is unique-identity so
   re-asserting a fact upserts onto the same entity."
  {fact/id-attr {:db/unique :db.unique/identity}})

(defn- present?
  "True when a fact with `id` is stored."
  [store id]
  (some? (kg/entid store [fact/id-attr id])))

(defn- record-version!
  "Append a history entry and return the new version number."
  [st-atom {:keys [added retracted timestamp]}]
  (-> (swap! st-atom
             (fn [st]
               (let [v (inc (count (:history st)))]
                 (update st :history conj {:version v
                                           :added (vec added)
                                           :retracted (vec retracted)
                                           :timestamp timestamp}))))
      :history
      count))

(defrecord StoreReasoner [store schema st clock]
  proto/IReasoner
  (assert-facts [_ facts opts]
    (let [ts ((or clock (constantly nil)))
          prepared (mapv (fn [f]
                           (-> (fact/validate-fact schema f)
                               (dissoc fact/id-attr)
                               fact/with-id))
                         facts)]
      (kg/transact! store prepared)
      (swap! st update :provenance
             (fn [p]
               (reduce (fn [acc f]
                         (assoc acc (get f fact/id-attr)
                                (fact/provenance (dissoc f fact/id-attr)
                                                 (assoc opts :timestamp ts))))
                       p prepared)))
      (let [ids (mapv #(get % fact/id-attr) prepared)]
        {:asserted ids
         :version (record-version! st {:added ids :retracted [] :timestamp ts})})))

  (retract-facts [_ facts _opts]
    (let [ts ((or clock (constantly nil)))
          ids (mapv (fn [f] (if (string? f) f (fact/fact-id f))) facts)
          present (filterv #(present? store %) ids)]
      (when (seq present)
        (kg/transact! store (mapv (fn [id] [:db/retractEntity [fact/id-attr id]]) present)))
      {:retracted present
       :version (record-version! st {:added [] :retracted present :timestamp ts})}))

  (query-raw [_ datalog-query]
    (if (and (map? datalog-query) (contains? datalog-query :inputs))
      (kg/query store (:query datalog-query) (:inputs datalog-query))
      (kg/query store datalog-query)))

  (get-schema [_] schema)

  proto/IMaterializedView
  (create-view [this view-name query]
    (swap! st assoc-in [:views view-name] {:query query
                                           :results nil
                                           :basis nil
                                           :refreshed-at nil})
    (proto/refresh-view this view-name))

  (refresh-view [this view-name]
    (if-let [v (get-in @st [:views view-name])]
      (let [basis (kg/db-snapshot store)]
        (if (identical? basis (:basis v))
          (assoc v :view view-name :refreshed? false)
          (let [updated {:query (:query v)
                         :results (proto/query-raw this (:query v))
                         :basis basis
                         :refreshed-at ((or clock (constantly nil)))}]
            (swap! st assoc-in [:views view-name] updated)
            (assoc updated :view view-name :refreshed? true))))
      (throw (ex-info "Unknown view" {:view view-name
                                      :known (vec (keys (:views @st)))}))))

  (drop-view [_ view-name]
    (swap! st update :views dissoc view-name)
    nil)

  (list-views [_]
    (vec (sort (keys (:views @st)))))

  proto/IIntrospect
  (explain [_ f]
    (let [id (if (string? f) f (fact/fact-id f))]
      (get-in @st [:provenance id])))

  (trace [this q]
    (let [rows (proto/query-raw this q)
          prov (:provenance @st)
          derive (fn derive [id depth]
                   (when-let [p (get prov id)]
                     (cond-> {:fact (:fact p) :source (:source p)}
                       (:rule-id p) (assoc :rule (:rule-id p))
                       (and (:premises p) (pos? depth))
                       (assoc :children (vec (keep #(derive % (dec depth))
                                                   (:premises p)))))))]
      {:query q
       :results (mapv (fn [row]
                        {:value row
                         :derivation (derive (first (filter prov row)) 8)})
                      rows)}))

  (diff [_ v1 v2]
    (let [hist (:history @st)
          [lo hi] (sort [(or v1 0) (or v2 0)])
          window (filterv #(and (> (:version %) lo) (<= (:version %) hi)) hist)
          added (into [] (mapcat :added) window)
          retracted (into [] (mapcat :retracted) window)
          net-added (vec (remove (set retracted) added))
          net-retracted (vec (remove (set added) retracted))]
      {:from lo
       :to hi
       :added net-added
       :retracted net-retracted
       :modified []})))

(defn reasoner
  "A reasoner over `store`.

   opts:
     :schema  malli schema every asserted fact must satisfy (nil = any)
     :clock   zero-arg fn returning the timestamp stamped on provenance
              (defaults to `java.time.Instant/now`)"
  [store {:keys [schema clock]}]
  (when-not (kg/kg-store? store)
    (throw (ex-info "not an IKGStore"
                    {:error :hive-logic.reasoner/not-a-store
                     :got   (some-> store class .getName)})))
  (->StoreReasoner store
                   schema
                   (atom {:provenance {} :views {} :history []})
                   (or clock #(java.time.Instant/now))))

(defn version
  "Current history version of `reasoner` — 0 before any assert or retract."
  [reasoner]
  (count (:history @(:st reasoner))))

(m/=> present?
      [:=> {:provenance/kind   :inferred-static
            :provenance/source "hive-carto.candidate.mallify.static"}
       [:cat :any :any] :boolean])
