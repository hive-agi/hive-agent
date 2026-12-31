;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.migrate
  "Migration service: legacy Datahike transcript stores into the Datalevin
   layout the loop resolves today.

   Legacy layout: <root>/datahike/<agent-id>
   Current layout: <root>/<project-id>/<agent-id>

   Strata:
     migrate.plan     verdict + outcome ADT, pure
     migrate.gateway  filesystem and ITranscriptStore effects
     this ns          railway composition of the two

   Contract:
     - `migrate-agent!` returns Result<MigrationOutcome>.
     - `migrate-all!` never aborts a batch on one agent: a failing agent
       becomes an `:outcome/failed` entry and the run continues.
     - A dry run performs no write and opens no target store."
  (:require [hive-agent.loop.transcript.migrate.gateway :as gw]
            [hive-agent.loop.transcript.migrate.plan :as plan]
            [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; Per-agent
;; =============================================================================

(defn- perform-copy!
  "Interpret a `:outcome/copy-required` verdict: translate and write the legacy
   entries, then settle the verdict with what was actually written."
  [gateway verdict legacy]
  (let [agent-id (:agent-id verdict)]
    (r/let-ok [{:keys [written failed]}
               (gw/copy-to-target! gateway agent-id (mapv plan/entry->tx legacy))]
      (r/ok (if (pos? failed)
              (plan/failed agent-id :migrate/partial-copy)
              (plan/settle verdict written))))))

(defn migrate-agent!
  "Copy one agent's legacy entries into its target store.

   opts: :agent-id (required), :dry-run?

   Returns Result<MigrationOutcome>. Idempotent: a target already holding at
   least the legacy count yields `:outcome/skipped` and writes nothing."
  [gateway {:keys [agent-id dry-run?]}]
  (r/let-ok [legacy       (gw/read-legacy gateway agent-id)
             :let         [legacy-count (count legacy)]
             target-count (if (zero? legacy-count)
                            (r/ok 0)
                            (gw/count-target gateway agent-id))
             :let         [verdict (plan/decide {:agent-id     agent-id
                                                 :legacy-count legacy-count
                                                 :target-count target-count
                                                 :dry-run?     (boolean dry-run?)})]]
    (adt-case plan/MigrationOutcome verdict
      :outcome/copy-required (perform-copy! gateway verdict legacy)
      :outcome/empty         (r/ok verdict)
      :outcome/dry-run       (r/ok verdict)
      :outcome/skipped       (r/ok verdict)
      :outcome/migrated      (r/ok verdict)
      :outcome/failed        (r/ok verdict))))

;; =============================================================================
;; Batch
;; =============================================================================

(defn- absorb
  "Turn a per-agent Result into an outcome, so one unreachable store cannot
   abort the batch."
  [agent-id res]
  (if (r/ok? res)
    (:ok res)
    (plan/failed agent-id (:error res))))

(defn migrate-all!
  "Run `migrate-agent!` over every legacy agent the gateway reports.

   opts: :dry-run?, :limit, :on-result (called with each outcome)

   Returns Result<{:agents n :migrated-entries n :by-status {variant n}
                   :results [MigrationOutcome ...]}>"
  [gateway {:keys [limit on-result] :as opts}]
  (r/let-ok [ids (gw/agent-ids gateway)]
    (r/ok (plan/tally
           (mapv (fn [agent-id]
                   (let [outcome (absorb agent-id
                                         (migrate-agent! gateway (assoc opts :agent-id agent-id)))]
                     (when on-result (on-result outcome))
                     outcome))
                 (cond->> ids limit (take limit)))))))

;; =============================================================================
;; Default wiring
;; =============================================================================

(defn run-migration!
  "Convenience entrypoint: build the store-backed gateway from opts and run
   the batch.

   opts: :root (required), :project-id, :dry-run?, :limit, :on-result"
  [{:keys [root] :as opts}]
  (if-not (string? root)
    (r/err :migrate/missing-root {:opts (dissoc opts :on-result)})
    (migrate-all! (gw/store-gateway opts) opts)))

(m/=> migrate-agent! [:=> [:cat :any [:map [:agent-id [:string {:min 1}]]]] :map])
(m/=> migrate-all! [:=> [:cat :any :map] :map])
(m/=> run-migration! [:=> [:cat :map] :map])
