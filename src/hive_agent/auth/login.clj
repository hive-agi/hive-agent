;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.login
  "Public OAuth flow facade — Layer 5.

   Two operations:

     (login!)         — run a fresh authorization-code flow with the
                        default flow (:claude-ai). Returns LoginOutcome.

     (login! opts)    — same, with overrides.

     (logout!)        — clear credentials from cache + disk. Returns
                        hive-dsl.result.

   `login!` composes the FSM (hive-agent.auth.fsm), the flow registry
   (hive-agent.auth.well-known), and the four protocol records
   (browser / listener / exchanger / store) into a single call. Tests
   inject stubs by passing them via opts; production calls (login!)
   with no arguments and gets defaults.

   Outcome ADT (LoginOutcome):
     :login/ok        — flow completed; credentials persisted
     :login/cancelled — user closed browser before completion
     :login/timeout   — listener exceeded :timeout-ms
     :login/error     — any other failure (transport, parse, store IO)"
  (:require [hive-agent.auth.auth-code-listener :as acl]
            [hive-agent.auth.browser :as br]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.fsm :as fsm]
            [hive-agent.auth.pkce :as pkce]
            [hive-agent.auth.token-exchanger :as tx]
            [hive-agent.auth.well-known :as wk]
            [hive-dsl.adt :refer [defadt adt-case]]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-agent.auth.schema :as as]))

;; =============================================================================
;; Outcome ADT
;; =============================================================================

(defadt LoginOutcome
  "Closed sum of possible results from a (login!) call."
  [:login/ok        {:credentials map?}]
  [:login/cancelled {:reason any?}]
  [:login/timeout   {:after-ms int?}]
  [:login/error     {:reason any? :details map?}])

;; =============================================================================
;; Result → outcome classification
;; =============================================================================

(defn ^:private classify-fsm-result
  "The FSM either reaches ::end with credentials or invokes h-error
   with :error. Map both to a LoginOutcome variant."
  [fsm-output]
  (let [{:keys [credentials error]} fsm-output]
    (cond
      credentials
      (login-outcome :login/ok {:credentials credentials})

      (and error (= :auth.callback/timeout (:error error)))
      (login-outcome :login/timeout {:after-ms (:after-ms error)})

      (and error (= :auth.callback/provider-error (:error error))
           (#{"access_denied" "user_cancelled"} (:provider-error error)))
      (login-outcome :login/cancelled {:reason (:provider-error error)})

      error
      (login-outcome :login/error {:reason (:error error)
                                   :details (dissoc error :error)})

      :else
      (login-outcome :login/error {:reason :unknown
                                   :details {:fsm-output fsm-output}}))))

(def Outcome
  "A LoginOutcome ADT value."
  [:multi {:dispatch :adt/variant}
   [:login/ok [:map [:adt/type [:= :LoginOutcome]] [:adt/variant [:= :login/ok]] [:credentials :map]]]
   [:login/cancelled [:map [:adt/type [:= :LoginOutcome]] [:adt/variant [:= :login/cancelled]] [:reason :any]]]
   [:login/timeout [:map [:adt/type [:= :LoginOutcome]] [:adt/variant [:= :login/timeout]] [:after-ms [:maybe :int]]]]
   [:login/error [:map [:adt/type [:= :LoginOutcome]] [:adt/variant [:= :login/error]] [:reason :any] [:details :map]]]])

(m/=> classify-fsm-result [:=> [:cat [:maybe :map]] Outcome])

;; =============================================================================
;; Resources builder
;; =============================================================================

(defn ^:private build-resources
  "Construct the FSM resources map by overlaying user opts on defaults.
   Returns hive-dsl.result so flow-resolution failures short-circuit."
  [opts]
  (r/let-ok [flow-cfg-res (wk/flow-config (or (:flow opts) wk/default-flow))]
    (let [flow-cfg (-> flow-cfg-res
                       (assoc :flow (or (:flow opts) wk/default-flow)))
          ;; Apply overrides AFTER flow lookup so user knobs win:
          flow-cfg (cond-> flow-cfg
                     (:authorize-url opts) (assoc :authorize-url (:authorize-url opts))
                     (:client-id opts)     (assoc :client-id (:client-id opts))
                     (:scopes opts)        (assoc :scopes (:scopes opts)))]
      (r/ok
       {:listener    (or (:listener opts) (acl/default-listener))
        :browser     (or (:browser opts)  (br/default-browser))
        :exchanger   (or (:exchanger opts)
                         (tx/default-exchanger (:token-url flow-cfg)))
        :store       (or (:store opts)    (cs/default-store))
        :flow-config flow-cfg
        :pkce-fn     (or (:pkce-fn opts)  pkce/fresh-pkce-bundle)
        :now-fn      (or (:now-fn opts)   #(System/currentTimeMillis))
        :timeout-ms  (or (:timeout-ms opts) 120000)}))))

(def LoginOpts
  "login! options; every key is optional (see login!)."
  [:map
   [:flow {:optional true} [:maybe :keyword]]
   [:timeout-ms {:optional true} [:maybe :int]]
   [:authorize-url {:optional true} [:maybe :string]]
   [:client-id {:optional true} [:maybe :string]]
   [:scopes {:optional true} [:maybe [:sequential :string]]]
   [:listener {:optional true} :any]
   [:browser {:optional true} :any]
   [:exchanger {:optional true} :any]
   [:store {:optional true} :any]
   [:pkce-fn {:optional true} [:maybe as/Fn]]
   [:now-fn {:optional true} [:maybe as/Fn]]])

(def Resources
  "The FSM resources build-resources assembles."
  [:map
   [:listener acl/Listener] [:browser br/Browser] [:exchanger tx/Exchanger] [:store cs/Store]
   [:flow-config [:map [:flow :keyword]]]
   [:pkce-fn as/Fn] [:now-fn as/Fn] [:timeout-ms :int]])

(m/=> build-resources
  [:=> [:cat LoginOpts]
   [:or [:map [:ok Resources]] [:map [:error :keyword]]]])

;; =============================================================================
;; Public API
;; =============================================================================

(defn login!
  "Run a fresh OAuth authorization-code flow.

   Options (all optional — defaults work for production):
     :flow          keyword     Flow key in well-known/flows. Default :claude-ai.
     :timeout-ms    long        Listener timeout. Default 120000.
     :authorize-url string      Override flow's authorize URL.
     :client-id     string      Override flow's client ID.
     :scopes        [string]    Override flow's scope list.

   Test seams (production callers should not pass these):
     :listener      IAuthCodeListener  Inject a stub.
     :browser       IBrowserOpener     Inject a stub.
     :exchanger     ITokenExchanger    Inject a stub.
     :store         ICredentialStore   Inject an in-memory store.
     :pkce-fn       0-arg fn → bundle  Make PKCE deterministic.
     :now-fn        0-arg fn → millis  Make timestamps deterministic.

   Returns a LoginOutcome ADT value. The outcome variants and their
   associated data are documented at the top of this namespace."
  ([] (login! {}))
  ([opts]
   (let [res-result (build-resources opts)]
     (if (r/err? res-result)
       (login-outcome :login/error {:reason (:error res-result)
                                    :details (dissoc res-result :error)})
       (let [resources (:ok res-result)
             fsm-out   (try
                         (fsm/run-login! resources)
                         (catch Throwable t
                           {:error (r/err :login/fsm-threw
                                          {:message (.getMessage t)
                                           :class   (-> t class .getName)})}))]
         (classify-fsm-result fsm-out))))))

(m/=> login!
  [:function
   [:=> [:cat] Outcome]
   [:=> [:cat LoginOpts] Outcome]])

(defn logout!
  "Clear OAuth credentials from in-memory cache AND remove the
   :claudeAiOauth section from the on-disk credentials file.

   Sibling keys in the same JSON file are preserved (matches
   claw-code's namespaced-keys-in-credentials.json round-trip
   contract). Idempotent — a missing file or already-absent
   :claudeAiOauth still returns ok.

   Returns hive-dsl.result."
  []
  (cs/wipe! (cs/default-store)))

(m/=> logout! [:=> [:cat] as/AnyResult])

;; =============================================================================
;; Outcome inspection helpers
;; =============================================================================

(defn ok-outcome?
  "True if outcome is :login/ok."
  [outcome]
  (adt-case LoginOutcome outcome
    :login/ok true
    :login/cancelled false
    :login/timeout false
    :login/error false))

(m/=> ok-outcome? [:=> [:cat Outcome] :boolean])

(defn outcome->result
  "Convert a LoginOutcome to a hive-dsl.result for callers that prefer
   the unified Result idiom over ADT match."
  [outcome]
  (adt-case LoginOutcome outcome
    :login/ok        (r/ok (:credentials outcome))
    :login/cancelled (r/err :login/cancelled {:reason (:reason outcome)})
    :login/timeout   (r/err :login/timeout {:after-ms (:after-ms outcome)})
    :login/error     (r/err :login/error
                            {:reason (:reason outcome)
                             :details (:details outcome)})))

(m/=> outcome->result
  [:=> [:cat Outcome]
   [:or [:map [:ok :map]]
    [:map [:error [:enum :login/cancelled :login/timeout :login/error]]]]])
