(ns hive-agent.events.core
  "Facade for hive-agent event taxonomy, builders, and dispatch.

   Existing loop code depends on this namespace, so it re-exports the smaller
   SRP namespaces without adding behavior. Loading this ns also loads
   `hive-agent.events.handlers`, which auto-registers default observers via
   defonce. Tests or alternate runtimes that need an empty registry can
   `remove-handler!` selectively after init."
  (:require [hive-agent.events.builders :as builders]
            [hive-agent.events.cofx]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.events.fx]
            [hive-agent.events.handlers]
            [hive-agent.events.taxonomy :as taxonomy]))

(def bounded-contexts taxonomy/bounded-contexts)
(def event-taxonomy taxonomy/event-taxonomy)

(def event builders/event)
(def session-started builders/session-started)
(def session-ended builders/session-ended)
(def turn-started builders/turn-started)
(def llm-response-received builders/llm-response-received)
(def tool-execution-requested builders/tool-execution-requested)
(def tool-execution-completed builders/tool-execution-completed)
(def transcript-entry-recorded builders/transcript-entry-recorded)
(def transcript-embed-pending  builders/transcript-embed-pending)
(def transcript-embed-ready    builders/transcript-embed-ready)
(def transcript-embed-failed   builders/transcript-embed-failed)
(def outcome-finalized builders/outcome-finalized)
(def message-queued builders/message-queued)
(def message-delivered builders/message-delivered)
(def message-dropped builders/message-dropped)
(def llm-request-started builders/llm-request-started)
(def llm-request-failed builders/llm-request-failed)
(def llm-retry-scheduled builders/llm-retry-scheduled)
(def llm-model-fallback builders/llm-model-fallback)
(def llm-auth-refreshed builders/llm-auth-refreshed)
(def llm-request-malformed builders/llm-request-malformed)
(def kg-compression-requested builders/kg-compression-requested)
(def kg-compression-completed builders/kg-compression-completed)
(def kg-compaction-repaired builders/kg-compaction-repaired)
(def headless-status-changed builders/headless-status-changed)
(def headless-spawn-completed builders/headless-spawn-completed)
(def headless-spawn-failed builders/headless-spawn-failed)
(def headless-dispatch-completed builders/headless-dispatch-completed)

(def headless-dispatch-timed-out builders/headless-dispatch-timed-out)
(def headless-dispatch-failed builders/headless-dispatch-failed)
(def budget-cost-accumulated builders/budget-cost-accumulated)

(def budget-extension-decided builders/budget-extension-decided)
(def presence-announced builders/presence-announced)
(def presence-departed builders/presence-departed)

(def emit! dispatch/emit!)
