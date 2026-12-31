;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.events
  "Observability event surface for the OAuth flow.

   Registers hive-events fx handlers that the login FSM emits via the
   `:fx` slot of its state-handler return values. These are NOT the
   I/O protocols that drive the flow (those are passed as FSM
   resources — see hive-agent.auth.fsm). They are the *observable*
   events external systems may listen to:

     :auth.flow/state-entered  — every state transition
     :auth.flow/code-received  — callback delivered an auth code
     :auth.flow/exchanged      — token exchange succeeded
     :auth.flow/persisted      — credentials saved to disk
     :auth.flow/completed      — full login succeeded
     :auth.flow/failed         — flow terminated in error

   Why register fx instead of inlining (println ...) or println-like
   logging: tests can swap the fx handler for a recorder; production
   can route to hive-events backbone (NATS, channel-broadcast); future
   extensions (e.g. metrics, kanban auto-task on failure) can register
   additional observers without touching the FSM.

   Idempotent: register-fx! and unregister-fx! are safe to call
   repeatedly. The login FSM does NOT depend on these being
   registered — if no fx handler exists for an emitted event, hive-
   events drops it silently (per re-frame convention). The flow
   completes either way."
  (:require [hive.events :as ev]
            [malli.core :as m]
            [hive-agent.auth.schema :as as]))

;; =============================================================================
;; Event keywords — the published surface
;; =============================================================================

(def fx-id ::log)

(def ^:private known-events
  "Events the auth FSM emits. Listed here for grep-discoverability and
   to serve as the contract for any external listener. Keys are the
   event keyword; values are a one-line description."
  {:auth.flow/state-entered          "FSM transitioned into a state. Payload: {:state ..., :prev ...}"
   :auth.flow/scope-policy-resolved  "Provider × scope-policy resolved at flow start. Payload: {:provider :kw, :policy :kw, :scopes [...], :flow :kw}"
   :auth.flow/code-received          "Auth code arrived at the loopback. Payload: {:state-prefix \"xx..\"}"
   :auth.flow/exchanged              "Token exchange succeeded. Payload: {:expires-at ms, :scopes [...]}"
   :auth.flow/persisted              "Credentials written to credential-store. Payload: {:path \"...\"}"
   :auth.flow/completed              "Login flow ended successfully. Payload: {:duration-ms n}"
   :auth.flow/failed                 "Login flow ended in error. Payload: {:reason :kw, :details {...}}"})

;; =============================================================================
;; Default fx handler — log to *out* with timestamp
;; =============================================================================

(defn ^:private default-log!
  "Default observer — print a single line to *out*. Replace via
   `set-observer!` to route elsewhere (e.g. metrics, hivemind shouts).

   Format: AUTH <event-kw> <payload-edn>"
  [{:keys [event payload]}]
  (println (str "AUTH " event " " (pr-str payload))))

(def Emission
  "What the :auth.flow/log fx hands its observer."
  [:map [:event :keyword] [:payload :any]])

(m/=> default-log! [:=> [:cat Emission] :nil])

(defonce ^:private observer-ref
  (atom default-log!))

(defn set-observer!
  "Replace the observer fn invoked by the :auth.flow/log fx. The fn
   receives `{:event ::keyword :payload {...}}`. Returns the previous
   observer."
  [f]
  (let [prev @observer-ref]
    (reset! observer-ref f)
    prev))

(m/=> set-observer! [:=> [:cat as/Fn] as/Fn])

;; =============================================================================
;; Registration — call once at namespace load
;; =============================================================================

(defn register-fx!
  "Register the auth.flow logging fx handler with hive-events.
   Idempotent — safe to call multiple times."
  []
  (ev/reg-fx fx-id (fn [payload] (@observer-ref payload)))
  fx-id)

(m/=> register-fx! [:=> [:cat] [:= ::log]])

(defn unregister-fx!
  "Remove the auth.flow fx registration. Used by tests that want to
   verify behavior with no observers registered."
  []
  (ev/unreg-fx fx-id))

(m/=> unregister-fx! [:=> [:cat] :boolean])

;; =============================================================================
;; Helper for FSM handlers — produce the {:fx [...]} fragment
;; =============================================================================

(defn fx-emit
  "Build a single-fx vector that emits `event` with `payload` via the
   registered fx handler. Used by FSM state handlers to attach
   observability without touching the global event bus directly:

     {:data new-data
      :fx   [(fx-emit :auth.flow/exchanged {:expires-at 12345})]}"
  [event payload]
  [fx-id {:event event :payload payload}])

(def FxEntry
  "One hive-events fx entry: [fx-id emission]."
  [:tuple [:= ::log] Emission])

(m/=> fx-emit [:=> [:cat :keyword :any] FxEntry])

;; =============================================================================
;; Auto-register on namespace load
;; =============================================================================

;; Side-effecting top-level form: registers the fx as soon as this ns
;; is required. Idempotent. Production paths require this ns directly
;; or transitively via hive-agent.auth.login; tests that want a clean
;; registry call (unregister-fx!) in a fixture.
(register-fx!)

(comment
  ;; Discoverability — known events:
  (keys known-events))
