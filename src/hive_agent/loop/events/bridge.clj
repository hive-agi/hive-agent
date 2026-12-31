(ns hive-agent.loop.events.bridge
  "Loop-side event bridge.

   Owns how loop domain facts are emitted. The loop core calls these verbs
   instead of knowing event builders or dispatch mechanics."
  (:require [hive-agent.events.builders :as builders]
            [hive-agent.events.core :as events]
            [malli.core :as m]))

(defn turn-started! [payload]
  (events/emit! (events/turn-started payload)))

(defn session-started! [payload]
  (events/emit! (events/session-started payload)))

(defn session-ended! [payload]
  (events/emit! (events/session-ended payload)))

(defn llm-response-received! [payload]
  (events/emit! (events/llm-response-received payload)))

(defn tool-execution-requested! [payload]
  (events/emit! (events/tool-execution-requested payload)))

(defn tool-execution-completed! [payload]
  (events/emit! (events/tool-execution-completed payload)))

(defn transcript-entry-recorded! [payload]
  (events/emit! (events/transcript-entry-recorded payload)))

(defn transcript-embed-failed! [payload]
  (events/emit! (events/transcript-embed-failed payload)))

(defn transcript-embed-ready! [payload]
  (events/emit! (events/transcript-embed-ready payload)))

(defn transcript-embed-pending! [payload]
  (events/emit! (events/transcript-embed-pending payload)))

(defn outcome-finalized! [payload]
  (events/emit! (events/outcome-finalized payload)))

(defn message-queued! [payload]
  (events/emit! (events/message-queued payload)))

(defn message-delivered! [payload]
  (events/emit! (events/message-delivered payload)))

(defn message-dropped! [payload]
  (events/emit! (events/message-dropped payload)))

(defn llm-request-started! [payload]
  (events/emit! (events/llm-request-started payload)))

(defn llm-request-failed! [payload]
  (events/emit! (events/llm-request-failed payload)))

(defn llm-retry-scheduled! [payload]
  (events/emit! (events/llm-retry-scheduled payload)))

(defn llm-model-fallback! [payload]
  (events/emit! (events/llm-model-fallback payload)))

(defn llm-auth-refreshed! [payload]
  (events/emit! (events/llm-auth-refreshed payload)))

(defn llm-request-malformed! [payload]
  (events/emit! (events/llm-request-malformed payload)))

(defn kg-compression-requested! [payload]
  (events/emit! (events/kg-compression-requested payload)))

(defn kg-compression-completed! [payload]
  (events/emit! (events/kg-compression-completed payload)))

(defn kg-compaction-repaired! [payload]
  (events/emit! (events/kg-compaction-repaired payload)))

(defn headless-status-changed! [payload]
  (events/emit! (events/headless-status-changed payload)))

(defn budget-cost-accumulated! [payload]
  (events/emit! (events/budget-cost-accumulated payload)))

(defn budget-extension-decided! [payload]
  (events/emit! (events/budget-extension-decided payload)))

(defn spawn-failed! [payload]
  (events/emit! (events/headless-spawn-failed payload)))

(defn spawn-completed! [payload]
  (events/emit! (events/headless-spawn-completed payload)))

(defn dispatch-completed! [payload]
  (events/emit! (events/headless-dispatch-completed payload)))

(defn dispatch-timed-out! [payload]
  (events/emit! (events/headless-dispatch-timed-out payload)))

(defn dispatch-failed! [payload]
  (events/emit! (events/headless-dispatch-failed payload)))

(defn presence-announced! [payload]
  (events/emit! (events/presence-announced payload)))

(defn presence-departed! [payload]
  (events/emit! (events/presence-departed payload)))

;; =============================================================================
;; Contracts: a verb returns the event it emitted, so it carries the contract
;; of the builder it forwards to.
;; =============================================================================

(defn- builder-schema [b]
  (get-in (m/function-schemas) ['hive-agent.events.builders b :schema]))

(m/=> turn-started! (builder-schema 'turn-started))
(m/=> session-started! (builder-schema 'session-started))
(m/=> session-ended! (builder-schema 'session-ended))
(m/=> llm-response-received! (builder-schema 'llm-response-received))
(m/=> tool-execution-requested! (builder-schema 'tool-execution-requested))
(m/=> tool-execution-completed! (builder-schema 'tool-execution-completed))
(m/=> transcript-entry-recorded! (builder-schema 'transcript-entry-recorded))
(m/=> transcript-embed-failed! (builder-schema 'transcript-embed-failed))
(m/=> transcript-embed-ready! (builder-schema 'transcript-embed-ready))
(m/=> transcript-embed-pending! (builder-schema 'transcript-embed-pending))
(m/=> outcome-finalized! (builder-schema 'outcome-finalized))
(m/=> message-queued! (builder-schema 'message-queued))
(m/=> message-delivered! (builder-schema 'message-delivered))
(m/=> message-dropped! (builder-schema 'message-dropped))
(m/=> llm-request-started! (builder-schema 'llm-request-started))
(m/=> llm-request-failed! (builder-schema 'llm-request-failed))
(m/=> llm-retry-scheduled! (builder-schema 'llm-retry-scheduled))
(m/=> llm-model-fallback! (builder-schema 'llm-model-fallback))
(m/=> llm-auth-refreshed! (builder-schema 'llm-auth-refreshed))
(m/=> llm-request-malformed! (builder-schema 'llm-request-malformed))
(m/=> kg-compression-requested! (builder-schema 'kg-compression-requested))
(m/=> kg-compression-completed! (builder-schema 'kg-compression-completed))
(m/=> kg-compaction-repaired! (builder-schema 'kg-compaction-repaired))
(m/=> headless-status-changed! (builder-schema 'headless-status-changed))
(m/=> budget-cost-accumulated! (builder-schema 'budget-cost-accumulated))
(m/=> budget-extension-decided! (builder-schema 'budget-extension-decided))
(m/=> spawn-failed! (builder-schema 'headless-spawn-failed))
(m/=> spawn-completed! (builder-schema 'headless-spawn-completed))
(m/=> dispatch-completed! (builder-schema 'headless-dispatch-completed))
(m/=> dispatch-timed-out! (builder-schema 'headless-dispatch-timed-out))
(m/=> dispatch-failed! (builder-schema 'headless-dispatch-failed))
(m/=> presence-announced! (builder-schema 'presence-announced))
(m/=> presence-departed! (builder-schema 'presence-departed))