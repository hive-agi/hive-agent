(ns hive-agent.loop.session.lifecycle
  "Session lifecycle boundary for run-agent.

   Owns start/end observability and resource finalization. The loop decides
   outcomes; this namespace publishes lifecycle facts and closes resources."
  (:require [hive-agent.events.core :as agent-events]
            [hive-agent.kg.store :as kg-store]
            [hive-agent.loop.outcomes :as outcomes]))

(defn start!
  "Publish session start facts. Non-fatal observer boundary.

   The hive-agent.events.handlers/handle-session-started handler forwards
   :loop/session-started to legacy `:transcript/session-started` — do NOT
   dispatch the legacy keyword directly here to avoid double fan-out.

   :project-id partitions the transcript store this event creates."
  [{:keys [agent-id model max-turns kg-compress? task project-id]}]
  (println (format "[loop] Starting agent %s | model=%s | max-turns=%d | kg-compress=%s"
                   agent-id model max-turns kg-compress?))
  (agent-events/emit! (agent-events/session-started
                       {:agent-id agent-id :model model :task task
                        :project-id project-id})))

(defn finish!
  "Close resources, publish session end facts, and convert outcome to result.

   ORDER IS LOAD-BEARING: `finalize` reads `kg-store/store-stats`, and on the
   DEFAULT Datalevin backend a closed store answers `{:closed? true}` instead
   of its counters. Closing first therefore destroyed :kg-stats on every real
   run — and the :loop/outcome-finalized event carried the same rubble. The
   close now runs in a `finally`, so it still happens on the error path.

   The hive-agent.events.handlers/handle-session-ended handler forwards
   :loop/session-ended to legacy `:transcript/session-ended` — do NOT
   dispatch the legacy keyword directly here to avoid double fan-out."
  [{:keys [agent-id store finalize]} outcome log-msg]
  (println log-msg)
  (try
    (let [result-map (outcomes/outcome->result-map outcome)
          ended      {:agent-id agent-id
                      :turns    (:turns result-map)
                      :outcome  (:adt/variant outcome)}]
      (agent-events/emit! (agent-events/session-ended ended)))
    (finalize outcome)
    (finally
      (kg-store/close! store))))
