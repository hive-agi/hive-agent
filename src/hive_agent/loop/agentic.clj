;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.agentic
  "TransparentAgenticLoop — IAgenticLoop implementation wrapping run-agent.

   Provides rich headless control over the in-process agentic loop:
   - Async start/abort lifecycle via future + volatile abort-flag
   - collect-response! with timeout via core.async promise-chan
   - Real-time cost tracking from OpenRouter usage data
   - Full transcript access
   - Mid-session constraints (budget, max-turns)
   - Message injection between turns via core.async channel

   Control gradient: TRANSPARENT — tool calls brokered in-process,
   caller sees every tool execution.

   Usage:
     (def loop (make-transparent-loop {:task \"List files\" :model \"moonshotai/kimi-k2.5\"}))
     (start! loop {})
     (collect-response! loop {:timeout-ms 30000})
     (cost loop)"
  (:require [hive-contracts.agent.ports :as proto]
            [hive-contracts.agent.session-state :as ss]
            [hive-agent.lifecycle.resources :as resources]
            [hive-agent.loop.core :as core]
            [hive-agent.loop.transcript :as transcript]
            [clojure.core.async :as async]
            [hive-agent.loop.budget.ask-port :as ask-port]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.hard-limit :as hard-limit]
            [hive-agent.loop.inbox :as inbox]
            [hive-agent.loop.io :as io]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.loop.result-snapshot :as snapshot]))

;; =============================================================================
;; One run of a loop
;; =============================================================================

(defn- message-text
  "What the model reads of MESSAGE, a plain text or an attributed {:text :origin}
   (hive-agent.flow/say!): a sender other than the coordinator is named. Pure."
  [message]
  (:content (inbox/user-message (inbox/inbound message (inbox/origin-of message)))))

(defn- lease-report
  "What `cost` adds for a started RUN: whether its thread still works, and how
   long it may go before its collector ends it (hive-agent.loop.hard-limit), nil
   while its lease has no clock or is not there yet."
  [{:keys [phase budget*]}]
  (when phase
    {:thread-live?    (= :live phase)
     :ms-to-hard-stop (when budget*
                        (hard-limit/budget-ms-to-hard-stop @budget* (tb/system-clock)))}))

(defn- claim-id!
  "Claim AGENT-ID for LOOP, so a message to that id finds it
   (hive-agent.loop.run-guard), or throw when another live loop holds it."
  [{:keys [run] :as loop} agent-id]
  (when-not (run-guard/claim! agent-id loop #(not= :ended (:phase @run)))
    (throw (ex-info (str "agent " agent-id " already has a running loop; refusing a second one")
                    {:error/type :loop/already-running :agent-id agent-id})))
  (swap! run assoc :phase :live))

(defn- run!!
  "run-agent on MERGED with the atoms of LOOP: its result, or the error result of
   a run that threw. Leaves the loop's session state at the run's end."
  [{:keys [state abort-flag message-queue transcript-log cost-atom constraints sidechain run]} merged]
  (try
    (let [result (core/run-agent
                  (assoc merged
                         :abort-flag           abort-flag
                         :message-queue        message-queue
                         :cost-atom            cost-atom
                         :transcript-log       transcript-log
                         :constraints-atom     constraints
                         :on-lease             #(swap! run assoc :budget* %)
                         :sidechain-transcript @sidechain))]
      ;; Capture sidechain from run-agent result (it may have been auto-created)
      (when-let [sc (:sidechain result)]
        (reset! sidechain sc))
      (swap! state assoc
             :session-state (ss/agent-session-state
                             (if (:aborted? result) :session/aborted :session/done))
             :turn (:turns result))
      result)
    (catch Throwable e
      (swap! state assoc :session-state (ss/agent-session-state :session/errored) :error (ex-message e))
      {:error true
       :result (str "Loop error: " (ex-message e))
       :error-message (ex-message e)
       :error-cause {:message (ex-message e)}
       :turns (:turn @state 0)
       :tool-calls-made 0})))

(defn- run-to-result!
  "Run LOOP on MERGED and deliver its result, once the run takes no message any
   more and its agent id is free again. Returns the result."
  [{:keys [run result-promise] :as loop} merged]
  (let [result (run!! loop merged)]
    (swap! run assoc :phase :ended)
    (run-guard/release! (:agent-id merged) loop)
    (async/put! result-promise result)
    result))

;; =============================================================================
;; TransparentAgenticLoop Record
;; =============================================================================

(defrecord TransparentAgenticLoop
           [state           ;; atom {:session-state AgentSessionState :turn 0}
            abort-flag      ;; volatile boolean
            result-promise  ;; core.async promise-chan — single result delivery
            message-queue   ;; core.async channel for injected messages
            transcript-log  ;; atom [message-maps...]
            cost-atom       ;; atom {:total-cost-usd 0.0 :prompt-tokens 0 :completion-tokens 0}
            constraints     ;; atom {:max-turns N :max-cost-usd N :follows-lease? bool}
            config          ;; start! config (task, model, etc.)
            run-future      ;; atom holding the future from (future (run-agent ...))
            sidechain       ;; atom — JsonlSidechainTranscript (set after start!)
            run]            ;; atom {:phase nil|:live|:ended :budget* TurnBudget-atom}

  proto/IAgenticLoop

  (start! [this start-config]
    (let [merged     (update (merge config start-config) :agent-id #(or % (io/generate-agent-id)))
          session-id (str "tal-" (System/currentTimeMillis) "-" (rand-int 10000))]
      (claim-id! this (:agent-id merged))
      ;; Transition to :session/running
      (swap! state assoc :session-state (ss/agent-session-state :session/running) :session-id session-id)
      ;; Launch run-agent in a future, delivering result to promise-chan
      (reset! run-future (future (run-to-result! this merged)))
      {:session-id session-id}))

  (abort! [_this]
    (vreset! abort-flag true)
    ;; A run that stands still for the answer to its plea is let go.
    (some-> (:budget* @run) plea/withdraw!)
    (swap! state assoc :session-state (ss/agent-session-state :session/aborted))
    {:aborted? true})

  (session-state [_this]
    (or (:session-state @state) (ss/agent-session-state :session/idle)))

  (send-message! [_this message]
    (if (= :ended (:phase @run))
      {:sent? false :reason :not-running}
      (do (async/put! message-queue (message-text message))
          {:sent? true})))

  (collect-response! [_this opts]
    (let [timeout-ms (or (:timeout-ms opts) 60000)]
      (async/alt!!
        result-promise ([v] v)
        (async/timeout timeout-ms) {:timeout true})))

  (cost [_this]
    (let [c @cost-atom]
      (merge {:total-cost-usd (:total-cost-usd c 0.0)
              :turns          (max (:turn @state 0) (:turns c 0))
              :tool-calls     (:tool-calls c 0)}
             (lease-report @run))))

  (transcript [_this]
    @transcript-log)

  (tool-results! [_this results]
    ;; In transparent mode, tool results are handled internally by run-agent.
    ;; This method is for external tool result injection if needed.
    (doseq [r results]
      (swap! transcript-log conj r))
    {:accepted? true})

  (hooks [_this]
    #{:cap/transparent :pre-tool-use :post-tool-use})

  (constrain! [_this new-constraints]
    ;; A limit set by hand is absolute; the one the run was started with moves
    ;; with its lease (hive-agent.loop.drive/constraints-now).
    (swap! constraints merge new-constraints
           (when (:max-turns new-constraints) {:follows-lease? false}))
    {:applied? true})

  snapshot/IResultSnapshot

  (last-result [_this]
    (when-let [f @run-future]
      (when (realized? f) @f)))

  proto/ISidechainTranscript

  (transcript-path [_this]
    (when-let [sc @sidechain]
      (proto/transcript-path sc)))

  (flush-transcript! [_this]
    (if-let [sc @sidechain]
      (proto/flush-transcript! sc)
      {:flushed? false :entries 0}))

  (transcript-since [_this cursor]
    (if-let [sc @sidechain]
      (proto/transcript-since sc cursor)
      [])))

;; =============================================================================
;; Constructor
;; =============================================================================

(defn make-transparent-loop
  "Create a new TransparentAgenticLoop with the given base config.

   Config keys (same as run-agent):
     :task           — Task description string (required)
     :model          — OpenRouter model ID
     :max-turns      — Maximum loop iterations
     :preset-content — System prompt preset string
     :tools          — Tool definitions override
     :api-key        — OpenRouter API key override
     :kg-compress?   — Per-turn KG-Compression (default: false; see run-agent)
     :token-budget   — Token budget for KG reconstruction
     :files          — Vector of file paths
     :cwd            — Working directory

   Returns: TransparentAgenticLoop (satisfies IAgenticLoop)"
  [config]
  (->TransparentAgenticLoop
   (atom {:session-state (ss/agent-session-state :session/idle) :turn 0}) ;; state
   (volatile! false)                              ;; abort-flag
   (async/promise-chan)                            ;; result-promise
   (async/chan 64)                                 ;; message-queue
   (atom [])                                      ;; transcript-log
   (atom {:total-cost-usd 0.0                     ;; cost-atom
          :prompt-tokens 0
          :completion-tokens 0})
   (atom (cond-> (select-keys config [:max-turns :max-cost-usd])  ;; constraints
           (:max-turns config) (assoc :follows-lease? true)))
   config                                          ;; config
   (atom nil)                                      ;; run-future
   (atom nil)                                      ;; sidechain (set on start!)
   (atom {})))                                     ;; run

;; =============================================================================
;; Factory Functions (for init.clj registration)
;; =============================================================================

(defn make-transparent-loop-factory
  "Return a factory function: (fn [ling-id config] -> TransparentAgenticLoop).
   The factory is used by the headless adapter to create loops per-ling.

   Registers the loop's per-ling core.async channels (message-queue,
   result-promise) with the ling's LingResources so `release-all!` closes
   them on kill. Registration is a no-op if the ling isn't in the registry
   (see resources/register-channel!).

   A config that declares a :turn-budget lease gets the hivemind judge's
   :ask-fn in it (hive-agent.loop.budget.ask-port), bound to this ling;
   off-host there is none and the judge falls through to policy."
  []
  (fn [ling-id config]
    (let [ctx  (assoc (ask-port/ask-context config) :agent-id ling-id)
          loop (make-transparent-loop (ask-port/with-ask-fn config ctx))]
      (resources/register-channel! ling-id (:message-queue loop))
      (resources/register-channel! ling-id (:result-promise loop))
      loop)))
