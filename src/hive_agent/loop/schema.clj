;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.schema
  "Malli value objects for the agentic loop's outer boundary — what a run is
   asked to do, and what it reports back.

   `run-agent` documented both shapes in prose only. They are the widest
   contract in the repo: every ling, every provider, every spawn mode passes
   through them, and `RunResult` is what the swarm reads to decide whether a
   task succeeded.

   RunConfig is OPEN and almost entirely optional, on purpose. It is a boundary
   vocabulary: hive-mcp's spawn path, the headless adapter, and direct callers
   each pass a different subset, and the loop resolves the rest from config and
   env. Only :task is genuinely required.

   RunResult is modelled as it is actually produced, by
   `outcomes/outcome->result-map`: a common quadruple plus at most one
   DISCRIMINATOR key naming how the run ended. `outcome-discriminators` is the
   closed set of those keys, asserted against the LoopOutcome ADT by
   loop.schema-test, so a new outcome variant cannot ship a discriminator the
   consumers do not know how to read."
  (:require [hive-spi.schema.registry :as reg]))

;; =============================================================================
;; Inbound — what a run is asked to do
;; =============================================================================

(def Strategy
  "Loop-strategy dispatch key for `strategy/response->event`."
  [:or :keyword :string])

(def RunConfig
  "The `run-agent` options map. Open: callers legitimately carry extra keys the
   loop forwards or ignores (:agent-id, :parent, :run-id, provider extras).

   :turn-budget is the lease spec (hive-agent.loop.budget/initial vocabulary,
   :initial for the first grant); :budget an already-built TurnBudget atom.

   :time-budget-ms is the run's optional wall-clock budget
   (hive-agent.loop.time-budget); absent means no limit.

   :requested-model is the model name the spawn asked for, before alias or
   prefix resolution, and :available-models the routed provider's served
   names; both come from hive-mcp's spawn ctx, are absent when it sent none,
   and are read only to name a provider rejection.

   :context-window is the window the context strategy believes in and
   :model-window the model's real one; both only feed window-fraction triggers."
  [:map {:closed false}
   [:task :string]
   [:model {:optional true} [:maybe :string]]
   [:requested-model {:optional true} :string]
   [:available-models {:optional true} [:sequential :string]]
   [:project-id {:optional true} [:maybe :string]]
   [:max-turns {:optional true} [:maybe :int]]
   [:turn-budget {:optional true} [:maybe :map]]
   [:time-budget-ms {:optional true} [:maybe :int]]
   [:budget {:optional true} :any]
   [:preset-content {:optional true} [:maybe :string]]
   [:preset {:optional true} [:maybe :string]]
   [:tools {:optional true} [:maybe [:vector :map]]]
   [:api-key {:optional true} [:maybe :string]]
   [:kg-compress? {:optional true} [:maybe :boolean]]
   [:effort {:optional true} [:maybe :keyword]]
   [:token-budget {:optional true} [:maybe :int]]
   [:context-window {:optional true} [:maybe pos-int?]]
   [:model-window {:optional true} [:maybe pos-int?]]
   [:files {:optional true} [:maybe [:vector :string]]]
   [:cwd {:optional true} [:maybe :string]]
   [:strategy {:optional true} Strategy]])

;; =============================================================================
;; Outbound — what the swarm reads
;; =============================================================================

(def outcome-discriminators
  "The keys `outcome->result-map` uses to name a non-clean ending. A result
   carrying NONE of these is a clean completion."
  #{:aborted? :error :max-turns? :constraint :repeat-break? :empty-reply?
    :time-budget? :context-budget? :truncated? :parked?})

(def RunResult
  "The legacy result map every consumer of a finished run reads.

   The quadruple is always present. At most one discriminator appears; its
   absence means the run completed cleanly, which is why the discriminator set
   must stay closed: a consumer that does not recognise a new key reads a
   truncated run as a success.

   :budget is the turn lease as it ended ({:initial :granted :used :hard-cap
   :extensions}); it is a projection, not a discriminator, so a run that was
   extended and then completed is still a clean completion."
  [:map {:closed false}
   [:result :string]
   [:turns :int]
   [:tool-calls-made :int]
   [:kg-path {:optional true} [:maybe :string]]
   [:kg-stats {:optional true} [:maybe :map]]
   [:budget {:optional true} [:maybe :map]]
   [:aborted? {:optional true} :boolean]
   [:error {:optional true} :boolean]
   [:max-turns? {:optional true} :boolean]
   [:constraint {:optional true} :keyword]
   [:repeat-break? {:optional true} :boolean]
   [:empty-reply? {:optional true} :boolean]
   [:time-budget? {:optional true} :boolean]
   [:context-budget? {:optional true} :boolean]
   [:truncated? {:optional true} :boolean]
   [:parked? {:optional true} :boolean]
   [:awaiter-id {:optional true} [:maybe :string]]])

(defn clean-completion?
  "True when `result` carries no outcome discriminator — the run finished on its
   own terms. Pure; the single reading of 'did this succeed', so consumers stop
   re-deriving it from whichever discriminator they happen to know about."
  [result]
  (not-any? #(contains? result %) outcome-discriminators))

;; =============================================================================
;; Registry
;; =============================================================================

(def registered
  {:hive-agent.loop/run-config RunConfig
   :hive-agent.loop/run-result RunResult
   :hive-agent.loop/strategy   Strategy})

(reg/register-all! registered)
