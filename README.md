<img src="doc/art/logic-banner.png" width="100%" alt="hive-logic: a bee at the centre of a search tree whose lit branches reach a solution">

# hive-logic

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-logic.svg)](https://clojars.org/io.github.hive-agi/hive-logic)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-logic)](https://cljdoc.org/d/io.github.hive-agi/hive-logic/CURRENT)
[![CI](https://github.com/hive-agi/hive-logic/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-logic/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

Datalog reasoning, rules as data, and a monotone fixpoint that computes the
provenance of everything it derives.

## What it gives you

- **Rules as data.** A rule is a map: an id, the predicate it derives, and a
  goal over a fact set. Goals are written with `core.logic`, so unification
  does the premise matching.
- **A fixpoint with real provenance.** `hive-logic.fixpoint/run` drives rules
  to convergence and records, for each derived fact, which rule fired and the
  premises it actually consumed. `trace` walks that back to asserted facts.
- **Late-bound stores.** Name a backend; the driver is resolved from the
  classpath at call time. No consumer inherits a storage engine.

## Install

```clojure
io.github.hive-agi/hive-logic {:mvn/version "0.2.1"}
```

The Datascript driver ships with the library. The other drivers are not declared
as dependencies: the `:datalevin` alias carries one, or supply your own.

## Deriving facts

```clojure
(require '[hive-logic.rule :as rule]
         '[hive-logic.fixpoint :as fp]
         '[clojure.core.logic :as l])

(def ancestor
  (rule/rule
   :ancestor :ancestor
   (fn [facts]
     (l/run* [pair]
       (l/fresh [a b c p q out]
         (l/== p [:parent a b]) (rule/factso facts p)
         (l/== q [:ancestor b c]) (rule/factso facts q)
         (l/== out [:ancestor a c])
         (l/== pair [out [p q]]))))
   "Transitivity of ancestry."))

(def fx (fp/run (rule/registry [ancestor])
                #{[:parent :ana :bo] [:parent :bo :cy] [:ancestor :bo :cy]}))

(fp/facts-of fx :ancestor)   ;; => #{[:ancestor :bo :cy] [:ancestor :ana :cy]}
(fp/trace fx [:ancestor :ana :cy])
;; => {:fact [...] :source :derived
;;     :via [{:rule-id :ancestor :round 1
;;            :premises [{:fact [:parent :ana :bo] :source :asserted} ...]}]}
```

A rule must be **monotone**: growing the input set never withdraws an output
pair. Termination rests on that plus a finite term universe — rules may
recombine terms already present, never invent them. `max-rounds` throws rather
than looping, so a non-monotone rule fails loudly.

## Lattices and their laws

The lattice port and its law check live in
[hive-contracts](https://github.com/hive-agi/hive-contracts), in the namespace
`hive-contracts.lattice`.

## Reasoner and stores

`hive-logic.core/create-reasoner` returns a value satisfying `IReasoner`,
`IMaterializedView` and `IIntrospect`, with the backend resolved through
`hive-logic.store`.

Known limits of the bundled Datascript backend, stated plainly:

- `query-raw` passes the query alone, so `:in` inputs and rule sets (`%`) do
  not reach the store.
- Provenance is held in an atom on the reasoner, not in the database — it is
  not queryable by Datalog and does not survive the process.
- A view is invalidated by datom **count**, so an equal-sized add and retract
  within one refresh window leaves it stale. This is cache invalidation, not
  incremental maintenance.
- `diff` reports `:added` and `:retracted`; `:modified` is always empty.

The fixpoint layer does not depend on any of that — it works over plain fact
sets.

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
