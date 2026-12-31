;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.turn.lifecycle
  "One agent turn as a declarative hive.events FSM with first-class
   lifecycle events.

   States: ::fsm/start (turn-start) -> ::llm-call -> ::tool-exec
           -> ::compress-check -> ::compress -> ::turn-end, and
           ::llm-call -> ::turn-end when the reply asks for no tools,
           any port state -> ::failed when its port answers an error.

   Ports (resources, injected at run time; every one is a plain fn):
     :call-llm   (fn [messages turn]) -> {:response r} | {:error e}
     :exec-tools (fn [tool-calls turn]) -> {:results [..]} | {:error e}
     :compress?  (fn [data]) -> truthy when history should be compressed
     :compress   (fn [messages turn]) -> {:messages m} | {:error e}
     :emit!      (fn [event]) fire-and-forget observer; a throwing
                 observer never changes the turn.

   Data (flows through the states):
     :turn         monotonic turn counter, incremented once at turn-start
     :messages     history going into and out of the turn
     :response     the last LLM reply
     :tool-results results of this turn's tool calls
     :outcome      :continue | :final | :error
     :error        the failing port's error, when :outcome is :error"
  (:require [hive.events.fsm :as fsm]))

(defn- emit
  "Hand `event` to the :emit! port; observation is never fatal."
  [{:keys [emit!]} event]
  (when emit!
    (try (emit! event) (catch Throwable _ nil))))

(defn- fail
  "Mark the turn failed at `stage` and say so."
  [resources data stage error]
  (emit resources {:event :turn/failed :turn (:turn data) :stage stage :error error})
  (assoc data :outcome :error :error error :failed-stage stage))

(defn- call-port
  "Call `port` with `args`; a throwing port answers an error, not an escape."
  [port & args]
  (try (apply port args)
       (catch Throwable t {:error {:message (ex-message t)}})))

(defn tool-calls
  "The tool calls an OpenAI-format `response` asks for, or nil."
  [response]
  (seq (or (:tool_calls response) (:tool-calls response))))

(defn turn-start-handler
  "Advance the turn counter once and clear the previous turn's results."
  [resources data]
  (let [turn (inc (or (:turn data) 0))]
    (emit resources {:event :turn/started :turn turn
                     :message-count (count (:messages data))})
    (-> data
        (assoc :turn turn)
        (dissoc :response :tool-results :outcome :error :failed-stage))))

(defn llm-call-handler
  "Ask the :call-llm port for the next reply and append it to history."
  [{:keys [call-llm] :as resources} {:keys [messages turn] :as data}]
  (let [answer (call-port call-llm messages turn)]
    (if-let [error (:error answer)]
      (fail resources data :llm-call error)
      (let [response (:response answer)]
        (emit resources {:event :turn/llm-responded :turn turn
                         :tool-call-count (count (tool-calls response))})
        (-> data
            (assoc :response response)
            (update :messages (fnil conj []) response))))))

(defn tool-exec-handler
  "Run the reply's tool calls through the :exec-tools port."
  [{:keys [exec-tools] :as resources} {:keys [response turn] :as data}]
  (let [answer (call-port exec-tools (tool-calls response) turn)]
    (if-let [error (:error answer)]
      (fail resources data :tool-exec error)
      (let [results (vec (:results answer))]
        (emit resources {:event :turn/tools-executed :turn turn
                         :result-count (count results)})
        (-> data
            (assoc :tool-results results)
            (update :messages (fnil into []) results))))))

(defn compress-check-handler
  "Ask the :compress? port whether history should be compressed now."
  [{:keys [compress?]} data]
  (assoc data :compress? (boolean (and compress?
                                       (try (compress? data)
                                            (catch Throwable _ false))))))

(defn compress-handler
  "Replace history with what the :compress port returns."
  [{:keys [compress] :as resources} {:keys [messages turn] :as data}]
  (let [answer (call-port compress messages turn)]
    (if-let [error (:error answer)]
      (fail resources data :compress error)
      (do (emit resources {:event :turn/compressed :turn turn
                           :before (count messages)
                           :after (count (:messages answer))})
          (assoc data :messages (vec (:messages answer)))))))

(defn turn-end-handler
  "Close the turn: :continue when tools ran, :final when the reply was text."
  [resources {:keys [turn response] :as data}]
  (let [outcome (if (tool-calls response) :continue :final)]
    (emit resources {:event :turn/ended :turn turn :outcome outcome})
    (-> data (assoc :outcome outcome) (dissoc :compress?))))

(defn- failed? [data] (= :error (:outcome data)))

(def turn-lifecycle-spec
  "FSM spec for one agent turn. Dispatch predicates read only the data map."
  {:fsm {::fsm/start
         {:handler    turn-start-handler
          :dispatches [[::llm-call (constantly true)]]}

         ::llm-call
         {:handler    llm-call-handler
          :dispatches [[::failed    failed?]
                       [::tool-exec (fn [data] (some? (tool-calls (:response data))))]
                       [::turn-end  (constantly true)]]}

         ::tool-exec
         {:handler    tool-exec-handler
          :dispatches [[::failed         failed?]
                       [::compress-check (constantly true)]]}

         ::compress-check
         {:handler    compress-check-handler
          :dispatches [[::compress (fn [data] (true? (:compress? data)))]
                       [::turn-end (constantly true)]]}

         ::compress
         {:handler    compress-handler
          :dispatches [[::failed   failed?]
                       [::turn-end (constantly true)]]}

         ::turn-end
         {:handler    turn-end-handler
          :dispatches [[::fsm/end (constantly true)]]}

         ::failed
         {:handler    (fn [_resources data] data)
          :dispatches [[::fsm/end (constantly true)]]}}
   :opts {:max-trace 20}})

(def compiled-fsm
  "Pre-compiled turn lifecycle FSM."
  (fsm/compile turn-lifecycle-spec))

(defn run-turn
  "Run one turn over `ports` (see the namespace doc) from `state`
   ({:turn n :messages [..]}). Returns the data map after the turn; its
   :outcome says whether the loop should continue, stop, or fail."
  [ports state]
  (fsm/run compiled-fsm ports {:data (select-keys state [:turn :messages])}))
