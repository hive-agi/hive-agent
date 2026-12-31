(ns hive-agent.loop.turn.input
  "Prepare per-turn user input before the LLM call."
  (:require [hive-agent.loop.hooks :as hooks]))

(defn user-message [m]
  {:role "user" :content (str m)})

(defn prepare!
  "Drain queued user messages, append to history, record transcript side effects."
  [{:keys [messages message-queue transcript-log sidechain turn]}]
  (let [injected (hooks/drain-message-queue message-queue)
        user-msgs (map user-message injected)]
    (doseq [msg user-msgs]
      (hooks/record-transcript! transcript-log msg
                                :sidechain sidechain
                                :turn turn))
    {:messages (into messages user-msgs)
     :injected injected}))
