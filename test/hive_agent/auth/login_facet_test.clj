(ns hive-agent.auth.login-facet-test
  "Facets for hive-agent.auth.login: the outcome helpers from their
   contracts over generated LoginOutcome values, and a golden over login!
   with every port stubbed (no browser, no socket, no token endpoint; an
   in-memory credential file)."
  (:require [hive-agent.auth.auth-code-listener :as acl]
            [hive-agent.auth.browser :as br]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.login :as login]
            [hive-agent.auth.token-exchanger :as tx]
            [hive-dsl.result :as r]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]))

(deftrifecta-from-schema ok-outcome?
  hive-agent.auth.login/ok-outcome?
  {:in              [:cat login/Outcome]
   :out             :boolean
   :rel             (fn [[o] out] (= out (= :login/ok (:adt/variant o))))
   :classify        (fn [_ out] out)
   :classify-domain #{true false}
   :classify-floor  10
   :num-tests       200})

(deftrifecta-from-schema outcome->result
  hive-agent.auth.login/outcome->result
  {:in        [:cat login/Outcome]
   :out       [:or [:map [:ok :map]] [:map [:error [:enum :login/cancelled :login/timeout :login/error]]]]
   :rel       (fn [[o] out]
                (if (= :login/ok (:adt/variant o))
                  (= out {:ok (:credentials o)})
                  (= (:error out) (:adt/variant o))))
   :num-tests 200})

(defn- memory-file []
  (let [state (atom nil)]
    (reify cs/ICredentialFile
      (file-stamp [_ _] (when @state {:mtime 1 :size 1}))
      (file-content [_ _] @state))))

(defn- stubbed-login
  "login! with the callback STATE the stub listener delivers."
  [callback exchange]
  (let [creds-file (str (System/getProperty "java.io.tmpdir") "/login-facet-" (System/nanoTime) ".json")]
    (login/login! {:listener  (acl/stub-listener callback)
                   :browser   (br/stub-browser)
                   :exchanger (tx/stub-exchanger {:exchange exchange})
                   :store     (cs/file-credential-store {:path creds-file :file-port (memory-file)})
                   :pkce-fn   (constantly {:verifier "verifier-fixture" :challenge "challenge-fixture"
                                           :state "state-fixture"})
                   :now-fn    (constantly 1000)})))

(deftest-golden login-outcomes-over-stubbed-ports
  "test/golden/auth/login-outcomes.edn"
  (let [creds (r/ok {:accessToken "access-fixture" :expiresAt 2000})]
    (into (sorted-map)
          {:ok        (stubbed-login (r/ok {:code "code-fixture" :state "state-fixture"}) creds)
           :mismatch  (stubbed-login (r/ok {:code "code-fixture" :state "other-state"}) creds)
           :timeout   (stubbed-login (r/err :auth.callback/timeout {:after-ms 5}) creds)
           :cancelled (stubbed-login (r/err :auth.callback/provider-error {:provider-error "access_denied"}) creds)
           :exchange  (stubbed-login (r/ok {:code "code-fixture" :state "state-fixture"})
                                     (r/err :token/http-failed {:status 400}))
           :bad-flow  (login/login! {:flow :no-such-flow})})))
