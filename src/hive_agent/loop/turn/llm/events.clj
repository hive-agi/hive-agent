(ns hive-agent.loop.turn.llm.events
  "Event-emission helpers for the LLM call orchestration.

   Each helper is a thin shim over `hive-agent.loop.events.bridge`
   that enforces the canonical payload shape and silently no-ops when
   `agent-id` is nil (so the same orchestration code runs in tests
   without backbone wiring).

   Stratification: this is L2 effects — emit-only, no atom state.
   Pure event shaping happens in the bridge target functions, which
   in turn dispatch to the registered :loop/* hive-events handlers."
  (:require [hive-agent.loop.events.bridge :as loop-events]))

(defn request-started!
  "Emit :loop/llm-request-started — one per call attempt."
  [agent-id turn model attempt]
  (when agent-id
    (loop-events/llm-request-started!
     {:agent-id agent-id :turn turn :model model :attempt attempt})))

(defn retry-scheduled!
  "Emit :loop/llm-retry-scheduled — one per retry decision."
  [agent-id turn model attempt delay-ms category]
  (when agent-id
    (loop-events/llm-retry-scheduled!
     {:agent-id agent-id :turn turn :model model
      :attempt attempt :delay-ms delay-ms :category category})))

(defn model-fallback!
  "Emit :loop/llm-model-fallback — one per fallback hop."
  [agent-id turn from to reason]
  (when agent-id
    (loop-events/llm-model-fallback!
     {:agent-id agent-id :turn turn :from from :to to :reason reason})))

(defn request-failed!
  "Emit :loop/llm-request-failed — one per terminal failure."
  [agent-id turn model attempts err-msg]
  (when agent-id
    (loop-events/llm-request-failed!
     {:agent-id agent-id :turn turn :model model
      :attempts attempts :error-message err-msg})))
