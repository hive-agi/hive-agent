(ns hive-agent.auth.fsm-test
  "Facets for hive-agent.auth.fsm: h-awaiting-callback from its contract
   over callbacks whose state matches or not, and a golden over each state
   handler driven with the stub ports. No socket, browser or endpoint."
  (:require [hive-agent.auth.auth-code-listener :as acl]
            [hive-agent.auth.browser :as br]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.fsm :as fsm]
            [hive-agent.auth.token-exchanger :as tx]
            [hive-dsl.result :as r]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private AwaitData
  "FSM data whose listener delivers a callback with state a or b, or a
   timeout; the FSM expects state a."
  [:map {:gen/schema [:enum "state-a" "state-b" :timeout]
         :gen/fmap   (fn [delivered]
                       {:pkce            {:state "state-a"}
                        :listener-handle {:await-fn (constantly
                                                     (if (= :timeout delivered)
                                                       (r/err :auth.callback/timeout {:after-ms 5})
                                                       (r/ok {:code "code-fixture" :state delivered})))}})}
   [:pkce [:map [:state :string]]]
   [:listener-handle [:map [:await-fn ifn?]]]])

(defn- delivered [data] ((get-in data [:listener-handle :await-fn])))

(deftrifecta-from-schema h-awaiting-callback
  hive-agent.auth.fsm/h-awaiting-callback
  {:in              [:cat :nil AwaitData]
   :out             fsm/Step
   :rel             (fn [[_ data] out]
                      (let [cb  (delivered data)
                            res (:result (:data out out))]
                        (cond (r/err? cb)                              (= cb res)
                              (not= "state-a" (get-in cb [:ok :state])) (= :auth.callback/state-mismatch (:error res))
                              :else                                    (= (r/ok "code-fixture") res))))
   :classify        (fn [[_ data] _]
                      (let [cb (delivered data)]
                        (cond (r/err? cb) :timeout (= "state-a" (get-in cb [:ok :state])) :ok :else :mismatch)))
   :classify-domain #{:ok :mismatch :timeout}
   :classify-floor  10
   :num-tests       200})

(defn- strip-fns
  "Handler data with the listener handle's fns dropped (they are not data)."
  [step]
  (let [d (:data step step)]
    (cond-> {:result (:result d)}
      (:authorize-url d) (assoc :authorize-url (:authorize-url d))
      (:code d)          (assoc :code (:code d))
      (:credentials d)   (assoc :credentials (:credentials d))
      (:fx step)         (assoc :fx (mapv (comp :event second) (:fx step))))))

(defn- handler-trace []
  (let [resources {:listener    (acl/stub-listener (r/ok {:code "code-fixture" :state "state-a"}))
                   :browser     (br/stub-browser)
                   :exchanger   (tx/stub-exchanger {:exchange (r/ok {:accessToken "access-fixture"})})
                   :store       (cs/file-credential-store
                                 {:path (str (System/getProperty "java.io.tmpdir") "/fsm-test-" (System/nanoTime) ".json")})
                   :flow-config {:authorize-url "https://example.invalid/authorize"
                                 :client-id "client-fixture" :scopes ["scope-a"]}
                   :now-fn      (constantly 1000)}
        data      {:pkce {:verifier "verifier-fixture" :challenge "challenge-fixture" :state "state-a"}
                   :started-at 400}
        start     (fsm/h-start resources data)
        listen    (fsm/h-listening resources data)
        launch    (fsm/h-launching resources listen)
        await     (fsm/h-awaiting-callback resources listen)
        exchange  (fsm/h-exchanging resources (assoc listen :code "code-fixture"))
        persist   (fsm/h-persisting resources {:credentials {:accessToken "access-fixture"}})
        cleanup   (fsm/h-cleanup resources (assoc listen :credentials {:accessToken "access-fixture"}))]
    {:start     (strip-fns start)
     :listening (strip-fns (update listen :result #(if (r/ok? %) :ok %)))
     :launching (strip-fns launch)
     :awaiting  (strip-fns await)
     :exchange  (strip-fns exchange)
     :persist   (strip-fns persist)
     :cleanup   (strip-fns cleanup)}))

(deftest-golden state-handlers-over-stub-ports
  "test/golden/auth/fsm-handlers.edn"
  (handler-trace))
