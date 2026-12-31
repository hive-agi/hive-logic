;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-logic.protocols
  "Core protocols for hive-logic reasoning system.
   
   IIntrospect enables transparent reasoning:
   - explain: Why does a fact exist? (provenance)
   - trace: Show full derivation chain for a query
   - diff: What changed between versions?")

(defprotocol IIntrospect
  "Protocol for introspecting reasoning state and provenance."
  
  (explain [this fact]
    "Why does this fact exist?
     
     Returns a provenance record:
     {:fact fact
      :source :asserted | :derived
      :rule-id (when derived)
      :premises (when derived) 
      :timestamp instant
      :actor agent-id}")
  
  (trace [this query]
    "Show derivation chain for a query result.
     
     Returns a tree of derivations:
     {:query query
      :results [{:value v
                 :derivation {:rule rule-id
                              :bindings {...}
                              :children [...]}}]}")
  
  (diff [this v1 v2]
    "What changed between two versions/timestamps?
     
     Returns:
     {:added [facts...]
      :retracted [facts...]
      :modified [{:fact f :old-value v1 :new-value v2}...]}"))

(defprotocol IReasoner
  "Protocol for Datalog reasoning operations."
  
  (assert-facts [this facts opts]
    "Assert facts with provenance tracking.")
  
  (retract-facts [this facts opts]
    "Retract facts, maintaining provenance history.")
  
  (query-raw [this datalog-query]
    "Execute raw Datalog query against backend.")
  
  (get-schema [this]
    "Return the Malli schema for this reasoner."))

(defprotocol IMaterializedView
  "Protocol for materialized view management."
  
  (create-view [this view-name query]
    "Create a new materialized view.")
  
  (refresh-view [this view-name]
    "Incrementally refresh a materialized view.")
  
  (drop-view [this view-name]
    "Drop a materialized view.")
  
  (list-views [this]
    "List all materialized views."))
