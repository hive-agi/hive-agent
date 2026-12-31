(ns hive-agent.loop.turn.transcript
  (:require [hive-agent.cost :as cost]
            [hive-agent.loop.events.bridge :as loop-events]
            [hive-agent.loop.io :as io :refer [assistant-message write-turn-metadata!]]
            [hive-agent.loop.hooks :as hooks :refer [accumulate-cost! record-transcript!]]
            [hive-dsl.result :as r]))

(defn emit-transcript-event!
  "Dispatch transcript event via hive-events bridge.

   The hive-agent.events.handlers/handle-transcript-entry-recorded handler
   forwards to legacy `hive-mcp.events.core/dispatch` — emitters MUST NOT
   call the legacy dispatcher directly to avoid double-fan-out."
  [agent-id turn response cost-usd]
  (r/rescue nil
    (loop-events/transcript-entry-recorded!
     {:agent-id agent-id
      :turn     turn
      :role     (keyword (or (:role response) "assistant"))
      :cost-usd cost-usd
      :response response})))

(defn record-turn!
  "Record transcript entries + turn metadata. Side-effecting.

   Bumps the cost-atom's :turns by one and adds the response's tool_calls
   count to its :tool-calls, so both are readable while the loop runs.
   Emits :budget/cost-accumulated when cost-atom is present so observers
   can react to per-turn cost deltas without polling the cost-atom."
  [transcript-log sidechain turn response cost-atom kg-path model kg-compress? agent-id]
  (let [prev-snap (when cost-atom @cost-atom)]
    (accumulate-cost! cost-atom response)
    (when cost-atom
      (swap! cost-atom #(-> %
                            (update :turns (fnil inc 0))
                            (update :tool-calls (fnil + 0) (count (:tool_calls response))))))
    (let [cost-usd (when cost-atom (:total-cost-usd @cost-atom 0.0))]
      (record-transcript! transcript-log (assistant-message response)
                          :sidechain sidechain :turn turn
                          :cost-usd cost-usd)
      (write-turn-metadata! kg-path turn
                            {:model        model
                             :content-len  (count (str (:content response)))
                             :tool-calls   (count (:tool_calls response))
                             :error        (:error response)
                             :kg-compress? kg-compress?})
      (emit-transcript-event! agent-id turn response cost-usd)
      (when (and cost-atom agent-id)
        (loop-events/budget-cost-accumulated!
         (cost/cost-event-payload agent-id turn prev-snap @cost-atom))))))
