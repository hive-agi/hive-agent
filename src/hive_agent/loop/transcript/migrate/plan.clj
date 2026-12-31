;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.migrate.plan
  "Pure decision layer for the legacy-transcript migration.

   Holds the outcome ADT, the census value object, and the total function
   from census to outcome. No I/O, no store handles, no paths — the whole
   namespace is referentially transparent and directly generative-testable."
  (:require [hive-dsl.adt :refer [defadt]]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; The outcome ADT
;; =============================================================================

(defadt MigrationOutcome
  "State of one agent's legacy transcript store.

   `:outcome/copy-required` is the only non-terminal variant: it is what
   `decide` emits when writes are owed, and the boundary resolves it into
   `:outcome/migrated` via `settle`."
  [:outcome/empty         {:agent-id string?}]
  [:outcome/dry-run       {:agent-id string? :legacy-count nat-int? :target-count nat-int?}]
  [:outcome/skipped       {:agent-id string? :legacy-count nat-int? :target-count nat-int?}]
  [:outcome/copy-required {:agent-id string? :legacy-count nat-int? :target-count nat-int?}]
  [:outcome/migrated      {:agent-id string? :legacy-count nat-int? :target-count nat-int?
                           :migrated nat-int?}]
  [:outcome/failed        {:agent-id string? :reason keyword?}])

(def terminal-variants
  "Variants that need no further work."
  #{:outcome/empty :outcome/dry-run :outcome/skipped :outcome/migrated :outcome/failed})

(def decidable-variants
  "Variants `decide` is allowed to produce. `:outcome/migrated` and
   `:outcome/failed` are boundary states — reachable only after a store was
   touched, so a pure verdict may never claim them."
  #{:outcome/empty :outcome/dry-run :outcome/skipped :outcome/copy-required})

;; =============================================================================
;; The census
;; =============================================================================

(def Count [:int {:min 0 :max 50}])

(def AgentCensus
  "What was observed about one agent before deciding anything.

   `:target-count` is 0 for an absent target: observing it must never bring
   a store into existence."
  [:map {:closed false}
   [:agent-id [:string {:min 1}]]
   [:legacy-count Count]
   [:target-count Count]
   [:dry-run? :boolean]])

(reg/register-all!
 {:hive-agent.transcript/agent-census      AgentCensus
  :hive-agent.transcript/migration-outcome MigrationOutcomeMalli})

(def ^:private valid-outcome? (m/validator MigrationOutcomeMalli))

(defn outcome?
  "True when x is a structurally valid MigrationOutcome: a known variant whose
   declared fields are all present and well-typed."
  [x]
  (boolean (and (map? x) (valid-outcome? x))))

;; =============================================================================
;; Decision (pure, total)
;; =============================================================================

(defn decide
  "Verdict for one agent from its census. Total over `AgentCensus`.

   Returns a `MigrationOutcome` drawn from `decidable-variants`:
     :outcome/empty          legacy store holds nothing
     :outcome/dry-run        reporting only, no write is owed
     :outcome/skipped        target already holds at least the legacy count
     :outcome/copy-required  writes owed"
  [{:keys [agent-id legacy-count target-count dry-run?]}]
  (cond
    (zero? legacy-count)
    (migration-outcome :outcome/empty {:agent-id agent-id})

    dry-run?
    (migration-outcome :outcome/dry-run
                       {:agent-id agent-id :legacy-count legacy-count
                        :target-count target-count})

    (>= target-count legacy-count)
    (migration-outcome :outcome/skipped
                       {:agent-id agent-id :legacy-count legacy-count
                        :target-count target-count})

    :else
    (migration-outcome :outcome/copy-required
                       {:agent-id agent-id :legacy-count legacy-count
                        :target-count target-count})))

(defn- fields
  "An ADT value's payload, without its dispatch keys. The generated
   constructor merges its data map LAST, so a payload still carrying
   `:adt/variant` would clobber the variant being constructed."
  [outcome]
  (dissoc outcome :adt/type :adt/variant))

(defn settle
  "Resolve a `:outcome/copy-required` verdict with the number of entries the
   boundary actually wrote. Any other variant passes through unchanged."
  [outcome written]
  (if (= :outcome/copy-required (:adt/variant outcome))
    (migration-outcome :outcome/migrated (assoc (fields outcome) :migrated written))
    outcome))

(defn failed
  "Terminal outcome for an agent whose store could not be reached."
  [agent-id reason]
  (migration-outcome :outcome/failed {:agent-id agent-id :reason reason}))

;; =============================================================================
;; Entry translation (pure)
;; =============================================================================

(defn entry->tx
  "Strip entity-local keys from a pulled entry so it can be transacted into a
   different database: drops :db/id, the :transcript/parent-msg ref, and any
   nil-valued attribute."
  [entry]
  (let [calls (into [] (comp (map #(dissoc % :db/id)) (remove empty?))
                    (:transcript/tool-calls entry))
        drop? (fn [[k v]] (or (nil? v)
                              (= k :db/id)
                              (= k :transcript/parent-msg)
                              (= k :transcript/tool-calls)))]
    (cond-> (into {} (remove drop?) entry)
      (seq calls) (assoc :transcript/tool-calls calls))))

;; =============================================================================
;; Reporting (pure)
;; =============================================================================

(defn tally
  "Fold per-agent outcomes into a migration report:
   {:agents n :migrated-entries n :by-status {variant count} :results [...]}"
  [outcomes]
  (let [os (vec outcomes)]
    {:agents           (count os)
     :migrated-entries (transduce (map #(:migrated % 0)) + 0 os)
     :by-status        (frequencies (map :adt/variant os))
     :results          os}))

(m/=> decide [:=> [:cat AgentCensus] MigrationOutcomeMalli])
(m/=> settle [:=> [:cat MigrationOutcomeMalli [:int {:min 0}]] MigrationOutcomeMalli])
(m/=> failed [:=> [:cat [:string {:min 1}] :keyword] MigrationOutcomeMalli])
(m/=> entry->tx [:=> [:cat :map] :map])
(m/=> tally [:=> [:cat [:sequential :map]] :map])
(m/=> outcome? [:=> [:cat :any] :boolean])
