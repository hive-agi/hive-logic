;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.fixpoint
  "Monotone fixpoint over a rule set, with computed provenance.

   Evaluation is NAIVE: every round re-runs every rule against the whole fact
   set and stops when a round adds nothing. Termination rests on rule
   monotonicity plus a finite term universe — rules may only recombine terms
   already present, never invent them. `max-rounds` is a backstop that throws
   rather than looping, so a non-monotone rule is a loud failure.

   Provenance here is DERIVED, not supplied: a fact's derivations record the
   rule that fired and the premises it actually consumed, so `trace` can walk
   back to the seed facts that carry a claim."
  (:require [clojure.set :as set]
            [hive-logic.fact :as fact]
            [hive-logic.protocols :as proto]
            [hive-logic.schema :as schema]
            [malli.core :as m]))

(def default-max-rounds
  "Rounds attempted before declaring non-convergence."
  100)

(defn- same-derivation?
  "True when `a` and `b` record the same rule firing on the same premises."
  [a b]
  (and (= (:derivation/rule-id a) (:derivation/rule-id b))
       (= (:derivation/premises a) (:derivation/premises b))))

(defn- record
  "`derivs` with `d` added under its fact, unless an equal derivation is held."
  [derivs d]
  (let [f    (:derivation/fact d)
        seen (get derivs f [])]
    (if (some #(same-derivation? % d) seen)
      derivs
      (assoc derivs f (conj seen d)))))

(defn run
  "Run `rules` over the `seed` fact set until no rule derives a new fact.

   Returns a `hive-logic.schema/Fixpoint`. Throws
   `:hive-logic.fixpoint/no-convergence` when `max-rounds` is exceeded."
  ([rules seed] (run rules seed {}))
  ([rules seed {:keys [max-rounds] :or {max-rounds default-max-rounds}}]
   (let [seed (set seed)]
     (loop [facts  seed
            derivs {}
            round  1]
       (if (> round max-rounds)
         (throw (ex-info "fixpoint did not converge"
                         {:error      :hive-logic.fixpoint/no-convergence
                          :max-rounds max-rounds
                          :fact-count (count facts)
                          :rule-ids   (set (keys rules))}))
         (let [fired     (for [r (vals rules)
                               [f premises] ((:rule/goal r) facts)]
                           {:derivation/fact     f
                            :derivation/rule-id  (:rule/id r)
                            :derivation/premises (vec premises)
                            :derivation/round    round})
               new-facts (into #{}
                               (comp (map :derivation/fact)
                                     (remove #(contains? facts %)))
                               fired)
               derivs'   (reduce record derivs fired)]
           (if (empty? new-facts)
             {:fixpoint/facts       facts
              :fixpoint/seed        seed
              :fixpoint/derived     (set/difference facts seed)
              :fixpoint/derivations derivs'
              :fixpoint/rounds      (dec round)}
             (recur (into facts new-facts) derivs' (inc round)))))))))

(defn seed?
  "True when `fact` was asserted rather than derived."
  [fixpoint fact]
  (contains? (:fixpoint/seed fixpoint) fact))

(defn derived?
  "True when `fact` was derived by some rule."
  [fixpoint fact]
  (contains? (:fixpoint/derived fixpoint) fact))

(defn explain
  "Derivations recorded for `fact`, or nil when it is a seed fact or unknown."
  [fixpoint fact]
  (get (:fixpoint/derivations fixpoint) fact))

(defn facts-of
  "Every fact in `fixpoint` whose predicate is `pred`."
  [fixpoint pred]
  (into #{} (filter #(= pred (first %))) (:fixpoint/facts fixpoint)))

(defn trace
  "Derivation tree for `fact`.

   Returns `{:fact f :source :asserted}` for a seed fact, else
   `{:fact f :source :derived :via [{:rule-id r :premises [<tree> ...]}]}`.
   A fact already on the current path is emitted as `:source :cycle` rather
   than recurred into."
  ([fixpoint fact] (trace fixpoint fact #{}))
  ([fixpoint fact path]
   (cond
     (contains? path fact) {:fact fact :source :cycle}
     (seed? fixpoint fact) {:fact fact :source :asserted}
     :else
     (if-let [ds (explain fixpoint fact)]
       {:fact   fact
        :source :derived
        :via    (mapv (fn [d]
                        {:rule-id  (:derivation/rule-id d)
                         :round    (:derivation/round d)
                         :premises (mapv #(trace fixpoint % (conj path fact))
                                         (:derivation/premises d))})
                      ds)}
       {:fact fact :source :unknown}))))

(defn provenance-of
  "Derivations recorded for `fact`, in the shared `hive-logic.fact/provenance`
   shape so a fixpoint and a reasoner explain themselves in one vocabulary.

   Premises are rendered as content ids, which is what `Provenance/:premises`
   holds. A seed fact reads as `:asserted` with no rule."
  [fixpoint f]
  (cond
    (seed? fixpoint f)
    (fact/provenance f {:source :asserted :timestamp nil})

    :else
    (when-let [ds (explain fixpoint f)]
      (let [d (first ds)]
        (fact/provenance f {:source    :derived
                            :rule-id   (:derivation/rule-id d)
                            :premises  (mapv fact/value-id (:derivation/premises d))
                            :timestamp nil})))))

(defrecord FixpointIntrospect [fixpoint]
  proto/IIntrospect
  (explain [_ f] (provenance-of fixpoint f))

  (trace [_ pred]
    (let [fs (if (keyword? pred)
               (facts-of fixpoint pred)
               #{pred})]
      {:query   pred
       :results (mapv (fn [f] {:value f :derivation (trace fixpoint f)})
                      (sort-by pr-str fs))}))

  (diff [_ v1 v2]
    (let [[lo hi]  (sort [(or v1 0) (or v2 0)])
          in-round (fn [r] (into #{}
                                 (comp (filter (fn [[_ ds]]
                                                 (some #(<= (:derivation/round %) r) ds)))
                                       (map key))
                                 (:fixpoint/derivations fixpoint)))]
      {:from      lo
       :to        hi
       :added     (vec (sort-by pr-str (set/difference (in-round hi) (in-round lo))))
       :retracted []
       :modified  []})))

(defn ->introspect
  "`fixpoint` behind `hive-logic.protocols/IIntrospect`, so a derivation is
   reachable from the same surface a reasoner exposes.

   `diff` reports only additions: a monotone fixpoint never retracts."
  [fixpoint]
  (->FixpointIntrospect fixpoint))

(m/=> seed?    [:=> [:cat :map :any] :boolean])
(m/=> derived? [:=> [:cat :map :any] :boolean])
(m/=> facts-of [:=> [:cat :map :keyword] [:set :any]])

(m/=> same-derivation?
      [:=> {:provenance/kind   :inferred-static
            :provenance/source "hive-carto.candidate.mallify.static"}
       [:cat :any :any] :boolean])
