;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.fsm
  "OAuth authorization-code flow as a hive-events FSM.

   The flow is a pure state machine over a data shape. Each state's
   handler reads `resources` (the injected protocols + flow-config)
   and `data` (the running tuple), invokes the relevant effect, and
   returns the next data — possibly with a `:fx` slot for telemetry.

   States (privileged ::start / ::end / ::error from hive.events.fsm):

     ::start             generate authorize-url, dispatch ::listening
     ::listening         start! listener, dispatch ::launching
     ::launching         open! browser, dispatch ::awaiting-callback
     ::awaiting-callback await callback (may timeout), dispatch ::exchanging
     ::exchanging        exchange-code! → credentials, dispatch ::persisting
     ::persisting        save! credentials, dispatch ::cleanup
     ::cleanup           stop! listener, dispatch ::end
     ::error             stop! listener (best-effort), terminal failure

   Every transition emits `:auth.flow/state-entered` via the events
   fx (see hive-agent.auth.events). Errors emit `:auth.flow/failed`.
   Success emits `:auth.flow/completed`.

   Railway: every effect-doing handler wraps its protocol call in
   try-effect* (or trusts the protocol's own Result return) and stores
   the Result under `:result`. The dispatch predicates branch:

     [(:state-name) (fn [d] (r/ok? (:result d)))]    → next state
     [::error       (fn [d] (r/err? (:result d)))]   → error state

   This makes the railway visible at the FSM-spec level — you can
   read the state machine without opening any handler body."
  (:require [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.auth-code-listener :as acl]
            [hive-agent.auth.browser :as br]
            [hive-agent.auth.events :as fx]
            [hive-agent.auth.pkce :as pkce]
            [hive-agent.auth.token-exchanger :as tx]
            [hive.events.fsm :as fsm]
            [hive.events.fx :as ev-fx]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-agent.auth.schema :as as]))

;; =============================================================================
;; Resources contract
;; =============================================================================
;;
;; resources passed to (fsm/run compiled-fsm resources {:data initial}):
;;
;;   {:listener     <IAuthCodeListener>
;;    :browser      <IBrowserOpener>
;;    :exchanger    <ITokenExchanger>
;;    :store        <ICredentialStore>
;;    :flow-config  {:authorize-url :token-url :client-id :scopes}
;;    :pkce-fn      0-arg fn → {:verifier :challenge :state}
;;    :now-fn       0-arg fn → epoch millis
;;    :timeout-ms   long, default 120000}
;;
;; data carried through transitions:
;;
;;   {:flow             :claude-ai            ;; selected flow keyword
;;    :pkce             {:verifier :challenge :state}
;;    :listener-handle  {:port :await-fn :stop-fn}
;;    :authorize-url    string                ;; built in ::start
;;    :code             string                ;; from callback
;;    :credentials      map                   ;; from exchange
;;    :result           Result                ;; last step's outcome
;;    :error            Result                ;; preserved on transition to ::error
;;    :started-at       millis}

;; =============================================================================
;; Telemetry helper — keeps handler bodies tight
;; =============================================================================

(defn ^:private with-trace
  "Wrap a handler so every successful transition emits
   :auth.flow/state-entered. Errors are emitted from the ::error
   handler so they're not double-fired."
  [state-id handler]
  (fn [resources data]
    (let [result (handler resources data)
          new-data (if (map? result) (:data result result) result)
          extra-fx (if (map? result) (:fx result []) [])]
      {:data new-data
       :fx   (into [(fx/fx-emit :auth.flow/state-entered
                                {:state state-id})]
                   extra-fx)})))

(def Wrapped
  "A handler's return with telemetry: the next data and its fx entries."
  [:map [:data [:map [:result as/AnyResult]]] [:fx [:sequential fx/FxEntry]]])

(def Step
  "A state handler's return: the next data (its :result the step's
   Result), or that data Wrapped with fx."
  [:or Wrapped [:map [:result as/AnyResult]]])

(m/=> with-trace [:=> [:cat :keyword as/Fn] as/Fn])

;; =============================================================================
;; State handlers — pure where possible; effectful steps wrap protocols
;; =============================================================================

(defn h-start
  "Pure data prep + emit the resolved (provider × scope-policy) tuple
   as the first observable fact about this flow. PKCE was seeded by
   run-login!; the authorize URL can't be built until the OS picks the
   listener port (h-listening). Beyond signalling ready, this state
   surfaces the policy choice so observers (metrics, audit, kanban) can
   record what was authorized for whom."
  [{:keys [flow-config]} data]
  {:data (assoc data :result (r/ok :prepared))
   :fx   [(fx/fx-emit :auth.flow/scope-policy-resolved
                      {:provider (:provider flow-config)
                       :policy   (some-> (:policy flow-config) :adt/variant)
                       :scopes   (:scopes flow-config)
                       :flow     (:flow flow-config)})]})

(m/=> h-start [:=> [:cat [:map [:flow-config {:optional true} [:maybe :map]]] :map] Wrapped])

(defn h-listening
  "Start the loopback listener. Stash handle. Authorize URL gets its
   port substituted now that the OS has assigned one."
  [{:keys [listener flow-config timeout-ms]
    :or {timeout-ms 120000}}
   {:keys [pkce] :as data}]
  (let [start-res (acl/start! listener
                              {:expected-state (:state pkce)
                               :timeout-ms     timeout-ms})]
    (if (r/err? start-res)
      (assoc data :result start-res)
      (let [handle    (:ok start-res)
            port      (:port handle)
            real-uri  (pkce/loopback-redirect-uri port)
            auth-url  (pkce/build-authorize-url
                       {:authorize-url  (:authorize-url flow-config)
                        :client-id      (:client-id flow-config)
                        :redirect-uri   real-uri
                        :scopes         (:scopes flow-config)
                        :state          (:state pkce)
                        :code-challenge (:challenge pkce)})]
        (assoc data
               :listener-handle handle
               :redirect-uri    real-uri
               :authorize-url   auth-url
               :result          (r/ok handle))))))

(m/=> h-listening
  [:=> [:cat [:map [:listener acl/Listener] [:flow-config :map]]
        [:map [:pkce [:map [:state :string] [:challenge :string]]]]]
   Step])

(defn h-launching
  "Open the authorize URL in the user's browser."
  [{:keys [browser]} {:keys [authorize-url] :as data}]
  (assoc data :result (br/open! browser authorize-url)))

(m/=> h-launching
  [:=> [:cat [:map [:browser br/Browser]] [:map [:authorize-url :string]]] Step])

(defn ^:private redact
  "Return a short prefix (≤8 chars) of `s` for diagnostic err maps,
   so the FSM never logs full state/code bytes."
  [^String s]
  (when (string? s)
    (subs s 0 (min 8 (count s)))))

(m/=> redact [:=> [:cat :any] [:maybe [:string {:max 8}]]])

(defn h-awaiting-callback
  "Block on the listener's await-fn. Pulls code+state from result.
   Validates the FSM's known state matches what the listener
   delivers — defense in depth (the listener already validated)."
  [_resources {:keys [listener-handle pkce] :as data}]
  (let [await-res ((:await-fn listener-handle))]
    (cond
      (r/err? await-res)
      (assoc data :result await-res)

      (not= (:state (:ok await-res)) (:state pkce))
      (assoc data :result (r/err :auth.callback/state-mismatch
                                 {:source          :fsm-defense-in-depth
                                  :received-prefix (redact (:state (:ok await-res)))
                                  :expected-prefix (redact (:state pkce))}))

      :else
      (let [code (:code (:ok await-res))]
        {:data (assoc data :code code :result (r/ok code))
         :fx   [(fx/fx-emit :auth.flow/code-received
                            {:state-prefix (redact (:state pkce))})]}))))

(m/=> h-awaiting-callback
  [:=> [:cat :any [:map [:listener-handle [:map [:await-fn as/Fn]]] [:pkce :map]]] Step])

(defn h-exchanging
  "Exchange the code for tokens via ITokenExchanger."
  [{:keys [exchanger flow-config now-fn]} {:keys [pkce code redirect-uri] :as data}]
  (let [now      (now-fn)
        ex-res   (tx/exchange-code! exchanger
                                    {:code         code
                                     :verifier     (:verifier pkce)
                                     :client-id    (:client-id flow-config)
                                     :redirect-uri redirect-uri
                                     :now-millis   now})]
    (if (r/err? ex-res)
      (assoc data :result ex-res)
      (let [creds (:ok ex-res)]
        {:data (assoc data :credentials creds :result ex-res)
         :fx   [(fx/fx-emit :auth.flow/exchanged
                            {:expires-at (:expiresAt creds)
                             :scopes     (:scopes creds)
                             :subscription (:subscriptionType creds)})]}))))

(m/=> h-exchanging
  [:=> [:cat [:map [:exchanger tx/Exchanger] [:flow-config :map] [:now-fn as/Fn]]
        [:map [:pkce :map]]]
   Step])

(defn h-persisting
  "Persist credentials via ICredentialStore.save!"
  [{:keys [store]} {:keys [credentials] :as data}]
  (let [save-res (cs/save! store credentials)]
    (if (r/err? save-res)
      (assoc data :result save-res)
      {:data (assoc data :result save-res)
       :fx   [(fx/fx-emit :auth.flow/persisted
                          {:path (:path store)})]})))

(m/=> h-persisting [:=> [:cat [:map [:store cs/Store]] :map] Step])

(defn h-cleanup
  "Stop the listener (idempotent). Emit completion event. Uses
   `now-fn` from resources (cofx) so test harnesses can pin
   duration-ms deterministically."
  [{:keys [listener now-fn] :or {now-fn #(System/currentTimeMillis)}}
   {:keys [listener-handle started-at credentials] :as data}]
  (let [_stop (acl/stop! listener listener-handle)
        now   (now-fn)]
    {:data (assoc data :result (r/ok credentials))
     :fx   [(fx/fx-emit :auth.flow/completed
                        {:duration-ms (when started-at (- now started-at))})]}))

(m/=> h-cleanup
  [:=> [:cat [:map [:listener acl/Listener] [:now-fn {:optional true} as/Fn]] :map] Wrapped])

(defn h-error
  "Privileged terminal error handler.

   Unlike normal-state handlers, hive.events.fsm passes us the FULL
   FSM map (not just data) and treats whatever we return as the run's
   final value — no :data/:fx unwrapping, no fx pipeline. So:

     - reach into `:data` for the err Result we're terminating on
     - stash it as `:error` so login/classify-fsm-result can read it
     - fire :auth.flow/failed synchronously (terminal states never
       have their fx vector processed by the run loop)
     - best-effort listener cleanup
     - return the raw data map, mirroring default-on-end's contract"
  [{:keys [listener]} fsm]
  (let [data (:data fsm)
        {:keys [listener-handle result]} data]
    (when listener-handle
      (try (acl/stop! listener listener-handle) (catch Exception _)))
    (try (ev-fx/do-fx-seq
          [(fx/fx-emit :auth.flow/failed
                       {:reason  (:error result)
                        :details (dissoc result :error)})])
         (catch Exception _))
    (assoc data :error result)))

(m/=> h-error
  [:=> [:cat [:map [:listener {:optional true} :any]] [:map [:data [:maybe :map]]]]
   [:map [:error :any]]])

;; =============================================================================
;; Predicates for dispatches
;; =============================================================================

(def ^:private result-ok? (fn [d] (r/ok? (:result d))))
(def ^:private result-err? (fn [d] (r/err? (:result d))))

;; =============================================================================
;; FSM Spec
;; =============================================================================

(def login-fsm-spec
  "Compiled at namespace load via `(fsm/compile login-fsm-spec)`.
   Every state has both an ok-branch and an error-branch dispatch;
   the railway is visible at the spec level."
  {:fsm
   {:hive.events.fsm/start
    {:handler    (with-trace ::start h-start)
     :dispatches [[::listening result-ok?]
                  [:hive.events.fsm/error result-err?]]}

    ::listening
    {:handler    (with-trace ::listening h-listening)
     :dispatches [[::launching result-ok?]
                  [:hive.events.fsm/error result-err?]]}

    ::launching
    {:handler    (with-trace ::launching h-launching)
     :dispatches [[::awaiting-callback result-ok?]
                  [:hive.events.fsm/error result-err?]]}

    ::awaiting-callback
    {:handler    (with-trace ::awaiting-callback h-awaiting-callback)
     :dispatches [[::exchanging result-ok?]
                  [:hive.events.fsm/error result-err?]]}

    ::exchanging
    {:handler    (with-trace ::exchanging h-exchanging)
     :dispatches [[::persisting result-ok?]
                  [:hive.events.fsm/error result-err?]]}

    ::persisting
    {:handler    (with-trace ::persisting h-persisting)
     :dispatches [[::cleanup result-ok?]
                  [:hive.events.fsm/error result-err?]]}

    ::cleanup
    {:handler    (with-trace ::cleanup h-cleanup)
     :dispatches [[:hive.events.fsm/end (constantly true)]]}

    :hive.events.fsm/error
    {:handler h-error}}

   :opts {:max-trace 200}})

(defonce compiled-login-fsm
  (delay (fsm/compile login-fsm-spec)))

(defn run-login!
  "Run the compiled login FSM with `resources` and an empty initial
   data map (with started-at + pkce primed). Returns whatever
   `fsm/run` returns — typically `(:data :credentials :result ...)`
   on success, or an exception if h-error throws."
  [resources]
  (let [{:keys [pkce-fn]} resources
        initial {:data {:pkce       (pkce-fn)
                        :started-at (System/currentTimeMillis)
                        :flow       (get-in resources [:flow-config :flow])}}]
    (fsm/run @compiled-login-fsm resources initial)))

(m/=> run-login! [:=> [:cat [:map [:pkce-fn as/Fn]]] [:maybe :map]])
