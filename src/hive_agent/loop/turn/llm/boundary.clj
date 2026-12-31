(ns hive-agent.loop.turn.llm.boundary
  "I/O boundary for LLM calls — the SINGLE seam where the agent reaches
   an external provider. Wraps `proto/chat-completion` in a Result so
   orchestration can compose with hive-dsl ROP.

   No retry, no fallback, no policy. One attempt, one Result.

   Stratification (CPPB):
     Boundary           — this ns: external I/O effect.
     L2 (orchestration) — hive-agent.loop.turn.llm: composes boundary +
                          policy + events into the retry loop."
  (:require [hive-agent.llm.protocol :as llm-proto]
            [hive-dsl.result :as r]))

(defn build-request
  "Pure: assemble the OpenRouter-format request map from primitives.
   Strips nil :provider and :api-key so the router falls through to its
   own resolution if the caller didn't pin them, and omits :tools when the
   caller offers none (the budget wrap-up turn), since a null tools field is
   not a request every provider accepts.

   `agent-id`, when given, rides along as :agent-id: the ChatGPT provider
   sends it as `prompt_cache_key`, without which the codex backend caches
   nothing (measured 2026-10-07: 0 of 6299 prompt tokens cached unkeyed,
   5888 keyed). OpenAI-compatible and Anthropic bodies are built from named
   fields, so the key never reaches their wire."
  ([messages model tool-schemas provider api-key]
   (build-request messages model tool-schemas provider api-key nil))
  ([messages model tool-schemas provider api-key agent-id]
   (build-request messages model tool-schemas provider api-key agent-id nil))
  ([messages model tool-schemas provider api-key agent-id effort]
   (cond-> {:messages messages :model model}
     tool-schemas (assoc :tools tool-schemas)
     provider     (assoc :provider provider)
     api-key      (assoc :api-key api-key)
     agent-id     (assoc :agent-id (str agent-id))
     effort       (assoc :effort effort))))

(defn call-once
  "Single chat-completion attempt. Returns a hive-dsl Result.

     {:ok response-map}   on success
     {:error :boundary/llm-call :exception e :status n :body s}
                          on any throwable

   Callers (orchestration L2) feed `:exception` to
   `hive-agent.loop.turn.llm.policy/classify-and-decide` to choose the
   retry/fallback/fail next step. `agent-id` keys the provider's prompt
   cache (see `build-request`).

   This is the single I/O seam — every other layer (policy, events,
   orchestration) is pure aside from event emission. Keeping the throw
   captured here means the rest of the pipeline composes via Result and
   adt-case, not via raw try/catch sprinkled across nses."
  ([router messages model tool-schemas provider api-key]
   (call-once router messages model tool-schemas provider api-key nil))
  ([router messages model tool-schemas provider api-key agent-id]
   (call-once router messages model tool-schemas provider api-key agent-id nil))
  ([router messages model tool-schemas provider api-key agent-id effort]
   (try
     (r/ok (llm-proto/chat-completion
            router
            (build-request messages model tool-schemas provider api-key agent-id effort)))
     (catch Exception e
       (r/err :boundary/llm-call
              {:exception e
               :status    (:status (ex-data e))
               :message   (ex-message e)
               :body      (some-> e ex-data :body str)})))))
