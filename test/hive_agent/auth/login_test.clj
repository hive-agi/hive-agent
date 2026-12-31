(ns hive-agent.auth.login-test
  "End-to-end FSM tests with stubbed protocols.

   Each test wires:
     - StubBrowserOpener  (records URL, never opens anything)
     - StubAuthCodeListener (delivers a pre-canned callback Result)
     - StubTokenExchanger (returns a pre-canned credential Result)
     - In-memory ICredentialStore (records the saved creds)

   Plus deterministic :pkce-fn and :now-fn so the FSM is fully reproducible."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.auth.auth-code-listener :as acl]
            [hive-agent.auth.browser :as br]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.events :as fx]
            [hive-agent.auth.login :as login]
            [hive-agent.auth.token-exchanger :as tx]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Quiet observer for tests
;; =============================================================================

(use-fixtures :each
  (fn [f]
    (let [prev (fx/set-observer! (fn [_] nil))]
      (try (f) (finally (fx/set-observer! prev))))))

;; =============================================================================
;; Helpers
;; =============================================================================

(def ^:private fixed-pkce
  {:verifier  "V-fixed-43-chars-aaaaaaaaaaaaaaaaaaaaaaa"
   :challenge "C-fixed-43-chars-bbbbbbbbbbbbbbbbbbbbbbb"
   :state     "S-fixed-43-chars-ccccccccccccccccccccccc"})

(defn ^:private in-memory-store []
  (let [state (atom nil)]
    (reify cs/ICredentialStore
      (read   [_]       (if @state (r/ok @state) (r/ok nil)))
      (save!  [_ creds] (reset! state creds) (r/ok creds))
      (clear! [_]       (reset! state nil) (r/ok nil))
      (wipe!  [_]       (reset! state nil) (r/ok nil)))))

(defn ^:private stub-resources [{:keys [callback exchange]}]
  (let [browser   (br/stub-browser)
        listener  (acl/stub-listener callback)
        exchanger (tx/stub-exchanger {:exchange exchange})
        store     (in-memory-store)]
    {:browser browser :listener listener :exchanger exchanger :store store}))

(defn ^:private run-login [stubs]
  (login/login!
   (merge stubs
          {:pkce-fn (constantly fixed-pkce)
           :now-fn  (constantly 9999)})))

;; =============================================================================
;; Happy path
;; =============================================================================

(deftest login-happy-path
  (let [stubs (stub-resources
               {:callback (r/ok {:code "the-code" :state (:state fixed-pkce)})
                :exchange (r/ok {:accessToken  "AT"
                                 :refreshToken "RT"
                                 :expiresAt    99999
                                 :scopes       ["u:i"]
                                 :subscriptionType "max"})})
        outcome (run-login stubs)]
    (testing "Outcome is :login/ok"
      (is (login/ok-outcome? outcome))
      (is (= "AT" (-> outcome :credentials :accessToken))))
    (testing "Browser was opened exactly once with an authorize URL"
      (let [opens @(:open-log (:browser stubs))]
        (is (= 1 (count opens)))
        (is (.contains ^String (first opens) "code_challenge="))
        (is (.contains ^String (first opens) (:state fixed-pkce)))))
    (testing "Token exchange received the auth code + PKCE verifier"
      (let [seen (-> stubs :exchanger :seen-atom deref :exchange)]
        (is (= "the-code"          (:code seen)))
        (is (= (:verifier fixed-pkce) (:verifier seen)))))
    (testing "Credentials persisted to the store"
      (is (= "AT" (-> (cs/read (:store stubs)) :ok :accessToken))))))

;; =============================================================================
;; Error branches
;; =============================================================================

(deftest login-callback-timeout
  (let [stubs (stub-resources
               {:callback (r/err :auth.callback/timeout {:after-ms 200})
                :exchange (r/ok {:accessToken "should-not-fire"})})
        outcome (run-login stubs)]
    (is (= :login/timeout (:adt/variant outcome)))
    (is (= 200 (:after-ms outcome)))))

(deftest login-provider-cancel
  (let [stubs (stub-resources
               {:callback (r/err :auth.callback/provider-error
                                 {:provider-error "access_denied"})
                :exchange (r/ok {})})
        outcome (run-login stubs)]
    (is (= :login/cancelled (:adt/variant outcome)))))

(deftest login-exchange-failure
  (let [stubs (stub-resources
               {:callback (r/ok {:code "C" :state (:state fixed-pkce)})
                :exchange (r/err :token/http-failed {:status 401 :body "Unauthorized"})})
        outcome (run-login stubs)]
    (is (= :login/error (:adt/variant outcome)))
    (is (= :token/http-failed (:reason outcome)))))

(deftest login-defense-state-mismatch
  (testing "FSM defense-in-depth: even if listener delivers ok with wrong state, FSM rejects"
    (let [stubs (stub-resources
                 {:callback (r/ok {:code "C" :state "WRONG-STATE"})
                  :exchange (r/ok {:accessToken "would-have-been"})})
          outcome (run-login stubs)]
      (is (= :login/error (:adt/variant outcome)))
      (is (= :auth.callback/state-mismatch (:reason outcome))))))

(deftest login-flow-resolution-error
  (testing "Unknown :flow keyword returns :login/error early"
    (let [outcome (login/login!
                   {:flow      :nonexistent
                    :pkce-fn   (constantly fixed-pkce)
                    :now-fn    (constantly 0)
                    :listener  (acl/stub-listener (r/ok {:code "C" :state "S"}))
                    :browser   (br/stub-browser)
                    :exchanger (tx/stub-exchanger {})
                    :store     (in-memory-store)})]
      (is (= :login/error (:adt/variant outcome)))
      (is (= :auth.flow/unknown (:reason outcome))))))

;; =============================================================================
;; Outcome helpers
;; =============================================================================

(deftest outcome->result-roundtrip
  (let [stubs (stub-resources
               {:callback (r/ok {:code "C" :state (:state fixed-pkce)})
                :exchange (r/ok {:accessToken "A"})})
        outcome (run-login stubs)
        result  (login/outcome->result outcome)]
    (is (r/ok? result))
    (is (= "A" (-> result :ok :accessToken)))))

;; =============================================================================
;; Event-driven assertions — the FSM emits scope-policy-resolved as the
;; first observable fact about each login. Verify payload shape so
;; downstream observers (metrics, audit, kanban) can rely on it.
;; =============================================================================

(deftest scope-policy-resolved-event-fires-once-per-login
  (testing "Default flow (:claude-ai) reports policy=:scope/full"
    (let [captured (atom [])
          prev (fx/set-observer! (fn [evt] (swap! captured conj evt)))]
      (try
        (run-login
         (stub-resources
          {:callback (r/ok {:code "C" :state (:state fixed-pkce)})
           :exchange (r/ok {:accessToken "A"})}))
        (let [policy-evts (filter #(= :auth.flow/scope-policy-resolved (:event %))
                                  @captured)]
          (is (= 1 (count policy-evts))
              "scope-policy-resolved fires exactly once per login")
          (let [payload (-> policy-evts first :payload)]
            (is (= :claude-ai  (:provider payload)))
            (is (= :scope/full (:policy payload)))
            (is (= 3           (count (:scopes payload))))
            (is (= :claude-ai  (:flow payload)))))
        (finally (fx/set-observer! prev))))))

(deftest scope-policy-resolved-event-reflects-inference-only-flow
  (testing "Selecting :claude-ai-inference-only reports policy=:scope/inference-only
            and a single-scope vector — no leakage of full-scope assumptions"
    (let [captured (atom [])
          prev (fx/set-observer! (fn [evt] (swap! captured conj evt)))]
      (try
        (login/login!
         (merge (stub-resources
                 {:callback (r/ok {:code "C" :state (:state fixed-pkce)})
                  :exchange (r/ok {:accessToken "A"})})
                {:flow    :claude-ai-inference-only
                 :pkce-fn (constantly fixed-pkce)
                 :now-fn  (constantly 0)}))
        (let [payload (->> @captured
                           (filter #(= :auth.flow/scope-policy-resolved (:event %)))
                           first
                           :payload)]
          (is (= :scope/inference-only      (:policy payload)))
          (is (= ["user:inference"]         (:scopes payload)))
          (is (= :claude-ai-inference-only  (:flow payload)))
          (is (= :claude-ai                 (:provider payload))))
        (finally (fx/set-observer! prev))))))
