(ns hive-agent.loop.outcomes
  "LoopOutcome + ConstraintCheck ADTs for the agentic loop.

   Extracted from hive-agent.loop.core (refactor plan hotspot 07).

   - LoopOutcome     — closed sum type for run-agent exit paths
   - ConstraintCheck — closed sum type for per-iteration dynamic constraint dispatch
   - outcome->result-map — convert LoopOutcome to the legacy result map shape
                           (back-compat contract with agentic.clj / headless_adapter.clj)
   - check-constraints   — pure dispatch that returns a ConstraintCheck value"
  (:require [hive-dsl.adt :as adt :refer [defadt adt-case]]
            [hive-agent.loop.schema :as lschema]
            [malli.core :as m]))

;; =============================================================================
;; LoopOutcome ADT (closed sum type for run-agent exit paths)
;; =============================================================================
;;
;; Prior to v0.8.0, run-agent returned untyped result maps that conflated
;; success, abort, error, max-turns, constraint-hit, and repeat-break exits.
;; LoopOutcome makes these explicit as a tagged union — exhaustive adt-case
;; dispatch enforces coverage of every variant at the single legacy boundary.

(defadt LoopOutcome
  "Terminal outcome of an agent loop run.

   Variants:
     :outcome/completed        — Normal completion (text-only LLM response)
     :outcome/aborted          — Abort-flag was set externally
     :outcome/error            — LLM call returned an error
     :outcome/max-turns        — Static max-turns limit exceeded
     :outcome/constraint-hit   — Dynamic constraint (budget/turns) exceeded
     :outcome/repeat-break     — Model stuck repeating same tool call
     :outcome/empty-reply      — Model kept replying with no text and no tool
                                 calls after the nudged retries ran out
     :outcome/time-budget      — The run's wall-clock budget ran out
                                 (hive-agent.loop.time-budget); the result is
                                 its wrap-up turn's report
     :outcome/truncated        — The model hit the output limit (finish_reason
                                 length) too many times in a row; resumable
     :outcome/parked           — The run ended on purpose to wait for an event
                                 (the park tool): not a failure, not a
                                 completion; :awaiter-id names the wait"
  [:outcome/completed      {:result string? :turns int? :tool-calls-made int? :kg-path string?}]
  [:outcome/aborted        {:turns int? :tool-calls-made int? :kg-path string?}]
  [:outcome/error          {:result string? :turns int? :tool-calls-made int? :kg-path string?}]
  [:outcome/max-turns      {:result string? :turns int? :tool-calls-made int? :kg-path string?}]
  [:outcome/constraint-hit {:constraint keyword? :turns int? :tool-calls-made int? :kg-path string?
                            :detail map?}]
  [:outcome/repeat-break   {:result string? :turns int? :tool-calls-made int? :kg-path string?}]
  [:outcome/empty-reply    {:result string? :turns int? :tool-calls-made int? :kg-path string?}]
  [:outcome/time-budget    {:result string? :turns int? :tool-calls-made int? :kg-path string?}]
  [:outcome/context-budget {:result string? :turns int? :tool-calls-made int? :kg-path string?}]
  [:outcome/truncated      {:result string? :turns int? :tool-calls-made int? :kg-path string?}]
  [:outcome/parked         {:result string? :turns int? :tool-calls-made int? :kg-path string?
                            :awaiter-id string?}])

(defn outcome->result-map
  "Convert a LoopOutcome ADT to the legacy result map shape for backward compat.
   Callers (agentic.clj, headless_adapter.clj) consume the map — this preserves
   their contract while the inner loop uses typed outcomes.

   Every non-:outcome/completed variant carries a discriminator key
   (:aborted? :error :max-turns? :constraint :repeat-break? :empty-reply?
   :time-budget?) so a
   consumer can
   tell a clean finish from a truncated one."
  [outcome]
  (adt-case LoopOutcome outcome
    :outcome/completed
    {:result          (:result outcome)
     :turns           (:turns outcome)
     :tool-calls-made (:tool-calls-made outcome)
     :kg-path         (:kg-path outcome)}

    :outcome/aborted
    {:result          "[ABORTED]"
     :turns           (:turns outcome)
     :tool-calls-made (:tool-calls-made outcome)
     :kg-path         (:kg-path outcome)
     :aborted?        true}

    :outcome/error
    {:result          (:result outcome)
     :turns           (:turns outcome)
     :tool-calls-made (:tool-calls-made outcome)
     :kg-path         (:kg-path outcome)
     :error           true}

    :outcome/max-turns
    {:result          (:result outcome)
     :turns           (:turns outcome)
     :tool-calls-made (:tool-calls-made outcome)
     :kg-path         (:kg-path outcome)
     :max-turns?      true}

    :outcome/constraint-hit
    {:result          (format "[CONSTRAINT: %s]" (name (:constraint outcome)))
     :turns           (:turns outcome)
     :tool-calls-made (:tool-calls-made outcome)
     :kg-path         (:kg-path outcome)
     :constraint      (:constraint outcome)}

    :outcome/repeat-break
    {:result          (:result outcome)
     :turns           (:turns outcome)
     :tool-calls-made (:tool-calls-made outcome)
     :kg-path         (:kg-path outcome)
     :repeat-break?   true}

    :outcome/empty-reply
    {:result          (:result outcome)
     :turns           (:turns outcome)
     :tool-calls-made (:tool-calls-made outcome)
     :kg-path         (:kg-path outcome)
     :empty-reply?    true}

    :outcome/time-budget
    (assoc (select-keys outcome [:result :turns :tool-calls-made :kg-path]) :time-budget? true)

    :outcome/context-budget
    (assoc (select-keys outcome [:result :turns :tool-calls-made :kg-path])
           :context-budget? true)

    :outcome/truncated
    {:result          (:result outcome)
     :turns           (:turns outcome)
     :tool-calls-made (:tool-calls-made outcome)
     :kg-path         (:kg-path outcome)
     :truncated?      true}

    :outcome/parked
    {:result          (:result outcome)
     :turns           (:turns outcome)
     :tool-calls-made (:tool-calls-made outcome)
     :kg-path         (:kg-path outcome)
     :parked?         true
     :awaiter-id      (:awaiter-id outcome)}))

;; Contract — inert data until a scoped malli.instrument enables it. The return
;; schema is the widest contract in the repo: RunResult is what the swarm reads
;; to decide whether a task succeeded.
(m/=> outcome->result-map [:=> [:cat :map] lschema/RunResult])

;; =============================================================================
;; ConstraintCheck ADT (closed sum type, exhaustive dispatch)
;; =============================================================================
;;
;; Fixes a silent constraint bypass bug that existed in the v0.4.0 cond branch:
;;
;;   (cond
;;     ...
;;     (when-let [reason (check-constraints ...)] reason)  ; <-- BUG
;;     (let [reason (check-constraints ...)] ...))
;;
;; The `when-let` form returns a TRUTHY value (the reason keyword) which cond
;; interprets as its predicate slot — so cond then evaluates the NEXT clause
;; as the body, causing check-constraints to run TWICE and the constraint to
;; be silently discarded on the first eval. Replacing with a tagged ADT and
;; `adt-case` dispatch eliminates the double-eval *by construction*: there is
;; exactly one call site, exactly one dispatch, exhaustiveness is enforced
;; by the compiler.

(defadt ConstraintCheck
  "Result of checking dynamic loop constraints for a single iteration.

   Variants:
     :constraint/ok                  — no constraint hit, continue
     :constraint/max-turns           — dynamic max-turns exceeded
     :constraint/budget-exceeded     — max-cost-usd exceeded"
  :constraint/ok
  [:constraint/max-turns       {:turn int? :limit int?}]
  [:constraint/budget-exceeded {:cost-usd number? :limit number?}])

(defn check-constraints
  "Check if dynamic constraints are exceeded. Returns a ConstraintCheck ADT value.

   Pure function (aside from deref). Single call site per iteration enforced
   by adt-case dispatch at the loop top — no risk of accidental double-eval."
  [constraints-atom turn cost-atom]
  (if-not constraints-atom
    (constraint-check :constraint/ok)
    (let [{:keys [max-turns max-cost-usd]} @constraints-atom
          cost-now (when cost-atom (:total-cost-usd @cost-atom 0.0))]
      (cond
        (and max-turns (> turn max-turns))
        (constraint-check :constraint/max-turns
                          {:turn (int turn) :limit (int max-turns)})

        (and max-cost-usd cost-atom (number? cost-now) (> cost-now max-cost-usd))
        (constraint-check :constraint/budget-exceeded
                          {:cost-usd (double cost-now)
                           :limit    (double max-cost-usd)})

        :else
        (constraint-check :constraint/ok)))))

;; =============================================================================
;; RetryAction ADT (decision output of policy/decide-action)
;; =============================================================================
;;
;; Pure: classify-llm-error → RetryAction. Replaces the prior {:action :retry/
;; :fallback/:fail} ad-hoc maps with an exhaustively-dispatchable closed sum.
;; The hive-mcp/agent-loop convention (see LoopOutcome above): every multi-way
;; decision crosses a boundary as an ADT, never as an untyped keyword map.

(defadt RetryAction
  "Decision returned by `hive-agent.loop.turn.llm.policy/decide-action`
   for a single LLM error event.

   Variants:
     :retry-action/retry    — retry SAME model after `delay-ms`
                              (used for :transient with attempts-remaining,
                               and :unknown with attempts < min(2, max-tries))
     :retry-action/fallback — current model exhausted, hop to fallback
                              (raised on :model-fallback,
                               :transient-exhausted, :unknown-exhausted)
     :retry-action/fail     — terminal, no retry, no fallback
                              (raised on :permanent / 401 / 403)"
  [:retry-action/retry    {:delay-ms int? :next-attempt int? :category keyword?}]
  [:retry-action/fallback {:reason keyword?}]
  [:retry-action/fail     {:error-message string?}])

;; =============================================================================
;; ModelOutcome ADT (per-model run result for retry+fallback orchestration)
;; =============================================================================
;;
;; `hive-agent.loop.turn.llm/run-model` returns a ModelOutcome.
;; `call-llm` dispatches over it via adt-case to decide whether to surface
;; the response, hop to a fallback model, or surface a terminal error.
;; This eliminates the prior FallbackTriggered exception-as-control-flow.

(defadt ModelOutcome
  "Result of running ONE model through the retry-and-classify orchestration.

   Variants:
     :model/ok        — got a successful response from the provider.
     :model/exhausted — retry budget hit OR error classifier said
                        :model-fallback / :*-exhausted; caller may now hop.
     :model/failed    — terminal classification (:permanent / 401 / 403);
                        no retry, no hop.
     :model/aborted   — abort-flag was deref-truthy during retry sleep."
  [:model/ok        {:response map?}]
  [:model/exhausted {:reason keyword?}]
  [:model/failed    {:error-message string?}]
  [:model/aborted   {}])