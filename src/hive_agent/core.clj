(ns hive-agent.core
  "hive-agent: agentic infrastructure.

   Implements the agent loop, KG-compressed context,
   and task dispatch algorithms that hive-mcp delegates to via
   requiring-resolve stubs.

   ## Modules
   - hive-agent.loop        — In-process agentic loop (multi-turn)
   - hive-agent.context      — V1 context builder (token budget)
   - hive-agent.kg           — Per-agent KG store, extractor, reconstructor
   - hive-agent.compression  — KG-Compression FSM (constant-size context)
   - hive-agent.dispatch     — KG-based task dispatch & orchestration

   ## KG-Compression (opt-in)
   The KG-Compression FSM can rebuild a constant-size context from typed KG
   nodes between turns. It is OFF by default: run-agent keeps raw history
   unless :kg-compress? true, :context-strategy \"kg\", or AGENT_KG_COMPRESS=true
   asks for it.

   ## Boundary
   hive-mcp defines protocols + stubs.
   hive-agent provides implementations.
   Connection: requiring-resolve at runtime."
  (:require [hive-agent.loop.core :as loop]
            [hive-agent.context.core :as context]
            [hive-agent.dispatch.core :as dispatch]
            [malli.core :as m]))

(defn version [] "0.4.3")

(m/=> version [:=> [:cat] [:string {:min 5}]])
