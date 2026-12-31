(ns hive-agent.loop.turn.llm.policy
  "Pure retry/fallback policy — no I/O, no atoms, no logging.

   Stratification (CPPB):
     L1 (calculations) — this ns. Classifier output → RetryAction.
     L2 (orchestration) — hive-agent.loop.turn.llm: drives the policy with
                          effects (sleep, emit, throw on fallback).
     Boundary           — hive-agent.loop.turn.llm.boundary: the LLM call.

   `decide-action` is the SINGLE point where retry vs. fallback vs. fail
   is decided. Drive it from REPL with synthetic exceptions to validate
   any new error category without touching live LLM endpoints."
  (:require [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.loop.retry :as retry]))

(defn decide-action
  "Pure: given an error category, attempt count, retry opts, and the
   underlying exception, return a `RetryAction` ADT value.

   Args:
     category — one of :transient :model-fallback :permanent :unknown
                (output of `hive-agent.loop.retry/classify-llm-error`)
     attempt  — 0-based attempt count for the CURRENT model
     opts     — retry config map (see `retry/default-llm-retry-opts`)
     e        — the source exception (only read for :permanent error msg)

   Returns one of:
     (retry-action :retry-action/retry    {:delay-ms ..  :next-attempt .. :category ..})
     (retry-action :retry-action/fallback {:reason ..})
     (retry-action :retry-action/fail     {:error-message ..})"
  [category attempt opts e]
  (let [max-tries (:max-retries opts)
        delay-ms  (retry/calculate-retry-delay attempt opts)]
    (case category
      :transient
      (if (< attempt max-tries)
        (outcomes/retry-action
         :retry-action/retry
         {:delay-ms delay-ms :next-attempt (inc attempt) :category :transient})
        (outcomes/retry-action
         :retry-action/fallback
         {:reason :transient-exhausted}))

      :model-fallback
      (outcomes/retry-action
       :retry-action/fallback
       {:reason :model-fallback})

      :permanent
      (outcomes/retry-action
       :retry-action/fail
       {:error-message (or (ex-message e) "permanent error")})

      ;; :unknown — be cautious, allow up to 2 retries before fallback.
      (if (< attempt (min 2 max-tries))
        (outcomes/retry-action
         :retry-action/retry
         {:delay-ms delay-ms :next-attempt (inc attempt) :category :unknown})
        (outcomes/retry-action
         :retry-action/fallback
         {:reason :unknown-exhausted})))))

(defn classify-and-decide
  "Convenience: classify the throwable, then decide. Pure composition.

   `classify-llm-error` is in hive-agent.loop.retry; we re-export the
   composition here so the policy ns is the SINGLE seam orchestrators
   need to depend on for retry decisions."
  [^Throwable e attempt opts]
  (decide-action (retry/classify-llm-error e) attempt opts e))
