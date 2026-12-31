(ns hive-agent.loop.turn.tool-step
  "Tool-execution branch for the :executing FSM state.

   Returns a discriminated map so loop.core can either exit the run
   or recur with updated state — recur must stay in tail position in
   the loop body, so this fn cannot call recur itself."
  (:require [hive-agent.loop.context-strategy :as cs]
            [hive-agent.loop.events.bridge :as loop-events]
            [hive-agent.loop.exits :as exits]
            [hive-agent.loop.hooks :as hooks]
            [hive-agent.loop.io :as io]
            [hive-agent.loop.turn.llm :as turn-llm]
            [hive-agent.compress.arrival :as arrival]
            [hive-agent.loop.repeat-break :as rb]
            [hive-agent.config :as config]
            [hive-agent.compress.observations :as observations]
            [hive-agent.compress.mask :as mask]
            [hive-agent.compress.stats :as compress-stats]
            [hive-agent.loop.observe :as observe]
            [hive-agent.loop.context-acon :as acon]))

(defn repeat-count*
  "Advance the identical-failure streak after tool execution. Pure.
   Only an identical tool call that failed again increments the streak;
   a successful call or a different call resets it."
  [streak response tool-results]
  (rb/step streak (rb/with-tool-results response tool-results)))

(defn compress-results
  "Tool results as they will enter history under arrival compression with
   `params`. Each result is matched to its call by id, for the tool name and the
   argument values the compressor may keep lines for. Answers
   {:results [...] :before n :after n} in estimated tokens.

   With `:retrieve? true` in `params` and an `agent-id`, every result that was
   shortened keeps its original in hive-agent.compress.observations and ends
   with a marker naming the `context_retrieve` handle that brings it back. A
   `:retrieve` map ({:max-chars n :whole-text :digest}) configures how retrieve
   answers for this agent and switches to the terse, targeted marker."
  ([params tool-calls tool-results] (compress-results params tool-calls tool-results nil))
  ([params tool-calls tool-results agent-id]
   ;; One implementation for both loops: hive-agent.compress.arrival.
   (arrival/compress-results params tool-calls tool-results agent-id)))

(defn- mask-messages
  "The :mask strategy for one turn: evict under window pressure, keep the
   originals for `context_retrieve`, configure its answers from `:retrieve`,
   and count the pass in hive-agent.compress.stats."
  [agent-id turn raw-messages compress-opts]
  (let [params (:mask compress-opts)
        window (or (cs/effective-window compress-opts)
                   (:window (merge mask/default-params params)))
        _      (when (map? (:retrieve params)) (observations/configure! agent-id (:retrieve params)))
        result (mask/apply-mask raw-messages params window
                                {:handle-of observations/handle
                                 :put!      #(observations/put! agent-id %1 %2)})]
    (compress-stats/record-mask! agent-id result)
    (when (pos? (:masked result))
      (println (format "[loop] Turn %d | mask: %d tool results evicted, %d -> %d tokens"
                       turn (:masked result) (:before result) (:after result))))
    (:messages result)))

(defn- next-messages
  "The context for the next turn, under this run's strategy.

   :raw    append-only history
   :kg     rebuild from the KG every turn (v0.3.0)
   :epoch  append-only inside a window, one rebuild at the boundary, with a raw
           tail carried across it (v0.4.0)
   :mask   append-only; under window pressure the oldest tool results become
           stubs whose originals `context_retrieve` brings back
           (hive-agent.compress.mask)
   :acon   append-only inside a window; at the boundary the `:acon/summariser`
           in compress-opts rewrites the middle as one carried-state message
           under `:acon/guideline` (hive-agent.loop.context-acon)

   The strategy is read from `compress-opts`, which already travels through the
   loop, so adding one did not widen a single signature between here and
   run-agent. A run with no strategy falls back to the legacy flag."
  [{:keys [agent-id turn response tool-results raw-messages
           kg-compress? store compress-opts]}]
  (let [strategy (or (:context-strategy compress-opts) (if kg-compress? :kg :raw))]
    (case strategy
      :raw raw-messages

      :mask (mask-messages agent-id turn raw-messages compress-opts)

      :kg
      (do
        (loop-events/kg-compression-requested!
         {:agent-id agent-id :turn turn :message-count (count raw-messages)})
        (let [result (cs/next-messages-compressed
                      store turn response tool-results raw-messages compress-opts)
              msgs   (:messages result)]
          (io/log-compression turn result)
          (loop-events/kg-compression-completed!
           {:agent-id     agent-id
            :turn         turn
            :before-count (count raw-messages)
            :after-count  (count msgs)
            :tokens       (or (:tokens result) 0)})
          msgs))

      :epoch
      (let [result (cs/next-messages-epoch
                    store turn response tool-results raw-messages compress-opts)
            msgs   (:messages result)]
        (when (:boundary? result)
          (loop-events/kg-compression-requested!
           {:agent-id agent-id :turn turn :message-count (count raw-messages)})
          (println (format "[loop] Turn %d | epoch boundary: %d messages -> %d (tail %d)"
                           turn (count raw-messages) (count msgs) (:tail result)))
          (loop-events/kg-compression-completed!
           {:agent-id     agent-id
            :turn         turn
            :before-count (count raw-messages)
            :after-count  (count msgs)
            :tokens       0}))
        msgs)

      :acon
      (let [result (acon/next-messages-acon
                    turn raw-messages
                    {:summariser  (:acon/summariser compress-opts)
                     :guideline   (:acon/guideline compress-opts)
                     :task        (:task compress-opts)
                     :epoch       (:epoch compress-opts)
                     :epoch-state (:epoch-state compress-opts)})
            msgs   (:messages result)]
        (when (:boundary? result)
          (println (format "[loop] Turn %d | acon boundary (%s): %d messages -> %d (tail %d)%s"
                           turn (:guideline-id result) (count raw-messages) (count msgs)
                           (:tail result)
                           (if-let [f (:fallback result)] (str " fallback " f) ""))))
        msgs)

      raw-messages)))

(defn process!
  "Run the tool-execution side-effects for one :executing turn.

   Inputs (single map):
     :agent-id :turn :response :total-tool-calls :repeat-count
     :messages :cwd :transcript-log :sidechain
     :kg-compress? :store :compress-opts :kg-path
     :budget (optional TurnBudget atom, reaches the tools' context)

   :repeat-count is the identical-failure streak from
   hive-agent.loop.repeat-break, not an integer. Only repeated identical
   failed tool calls advance it; the threshold is resolved by
   hive-agent.config/resolve-repeat-break (0 disables the guard).

   With `(:tool-output compress-opts)`, results are compressed on arrival
   before they enter history; the transcript still records the originals.

   Returns:
     {:type :exit  :outcome+log [outcome log-msg]}
     {:type :recur :messages msgs :total-tool-calls n :repeat-count streak}"
  [{:keys [agent-id run-id turn response total-tool-calls repeat-count messages
           cwd transcript-log sidechain budget allowed-tools disallowed-tools
           kg-compress? store compress-opts kg-path]}]
  (let [tool-calls (:tool_calls response)]
    (loop-events/tool-execution-requested!
     {:agent-id agent-id :turn turn :tool-calls tool-calls})
    (let [tool-results       (turn-llm/execute-tools tool-calls cwd agent-id turn budget
                                                      {:allowed-tools allowed-tools
                                                       :disallowed-tools disallowed-tools})
          new-repeat         (repeat-count* (or repeat-count rb/empty-streak) response tool-results)
          threshold          (config/resolve-repeat-break)
          messages+assistant (conj messages (io/assistant-message response))]
      (loop-events/tool-execution-completed!
       {:agent-id agent-id :turn turn :tool-results tool-results})
      (doseq [tr tool-results]
        (hooks/record-transcript! transcript-log tr
                                  :sidechain sidechain :turn turn))
      (let [sent         (if-let [params (:tool-output compress-opts)]
                           (let [{:keys [results before after]}
                                 (compress-results params tool-calls tool-results agent-id)]
                             (when (< after before)
                               (println (format "[loop] Turn %d | tool output %d -> %d tokens"
                                                turn before after)))
                             results)
                           tool-results)
            raw-messages (into messages+assistant sent)]
        (doseq [tr sent]
          (when (seq (observe/observers))
            (observe/notify-tool-result!
             (observe/tool-result-record
              {:agent-id agent-id :run-id run-id :turn turn}
              (first (filter #(= (:id %) (:tool_call_id tr)) tool-calls)) tr))))
        (if (rb/tripped? threshold new-repeat)
          (do
            (println (format "[loop] Turn %d | breaking: %s failed identically %d times"
                             turn (rb/tool new-repeat) (:count new-repeat)))
            {:type        :exit
             :outcome+log (exits/repeat-break
                           agent-id turn total-tool-calls tool-calls
                           kg-path tool-results)})
          (let [next-msgs (next-messages {:agent-id     agent-id
                                          :turn         turn
                                          :response     response
                                          :tool-results sent
                                          :raw-messages raw-messages
                                          :kg-compress? kg-compress?
                                          :store        store
                                          :compress-opts compress-opts})]
            (println (format "[loop] Turn %d | executed %d tool calls"
                             turn (count tool-calls)))
            {:type             :recur
             :messages         next-msgs
             :total-tool-calls (+ total-tool-calls (count tool-calls))
             :repeat-count     new-repeat}))))))
