(ns hive-agent.sandbox.registry-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.sandbox.registry :as registry]
            [hive-agent.sandbox.port :as port]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.tools.bridge :as bridge]
            [malli.core :as m]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.bb-agentic :as bba]))

(def calls (atom []))
(defrecord StubSandbox [enabled?]
  port/ISandbox
  (available? [_] enabled?)
  (exec! [_ _ request]
    (swap! calls conj [:exec request])
    {:exit 0 :output "stub-ok"})
  port/ISandboxLifecycle
  (close! [_] (swap! calls conj [:close])))

(defn fixture [f]
  (registry/register-backend! :test/stub (fn [_ opts] (->StubSandbox (:enabled? opts))))
  (try (f)
       (finally (registry/unregister-backend! :test/stub)
                (registry/close-run! "fixture"))))
(use-fixtures :each fixture)

(defn policy-case [[backend opts]]
  (select-keys (policy/resolve-policy {:sandbox/backend backend
                                       :sandbox/backend-opts opts} nil "/tmp/sandbox")
               [:sandbox/backend :sandbox/backend-opts :sandbox/root]))

(deftrifecta backend-policy
  hive-agent.sandbox.registry-test/policy-case
  {:golden-path "test/golden/sandbox/backend-policy.edn"
   :cases {:opaque [:test/stub {:future "value"}]
           :empty [:bwrap {}]}
   :gen (gen/tuple (gen/elements [:bwrap :test/stub]) (gen/map gen/keyword gen/string-alphanumeric))
   :pred #(and (keyword? (:sandbox/backend %)) (m/validate policy/Policy (merge policy/defaults %
                                                                                 {:sandbox/read-only [] :sandbox/allow-tools #{}})))
   :num-tests 25
   :mutations [["drops-backend" (fn [[_ opts]] (policy-case [:bwrap opts]))]]})

(defn resolution-case [backend]
  (let [p (policy/resolve-policy {:sandbox/backend backend} nil "/tmp/sandbox")]
    (port/available? (registry/resolve-backend p {:enabled? true}))))

(deftrifecta backend-resolution
  hive-agent.sandbox.registry-test/resolution-case
  {:golden-path "test/golden/sandbox/backend-resolution.edn"
   :cases {:registered :test/stub :unknown :test/missing}
   :gen (gen/elements [:test/stub :test/missing])
   :pred boolean?
   :num-tests 25
   :mutations [["always-refuse" (constantly false)]
               ["always-accept" (constantly true)]]})

(defn tool-call [name args]
  {:id "stub" :function {:name name :arguments args}})

(deftest a-registered-backend-receives-exec-and-closes-at-run-exit
  (reset! calls [])
  (let [p (policy/resolve-policy {:sandbox/backend :test/stub} nil "/tmp/sandbox")
        ctx (bridge/make-context {:cwd "/tmp/sandbox" :sandbox p :enabled? true
                                  :run-id "fixture" :cljw "/usr/bin/cljw"})]
    (is (= "stub-ok" (:content (bridge/execute-tool-call ctx (tool-call "bash" {:command "true"})))))
    (is (= :exec (ffirst @calls)))
    (registry/close-run! "fixture")
    (registry/close-run! "fixture")
    (is (= 1 (count (filter #{[:close]} @calls))))))

(deftest a-run-constructs-its-lifecycle-backend-once-across-turns
  (let [built (atom 0)]
    (registry/register-backend! :test/counted (fn [_ _] (swap! built inc) (->StubSandbox true)))
    (try
      (reset! calls [])
      (let [p (policy/resolve-policy {:sandbox/backend :test/counted} nil "/tmp/sandbox")
            c1 (bridge/make-context {:cwd "/tmp/sandbox" :sandbox p :run-id "per-turn"})
            c2 (bridge/make-context {:cwd "/tmp/sandbox" :sandbox p :run-id "per-turn"})]
        (is (= 1 @built) "the context is rebuilt every turn; the backend is not")
        (is (identical? (:sandbox-runner c1) (:sandbox-runner c2)))
        (registry/close-run! "per-turn")
        (is (= 1 (count (filter #{[:close]} @calls)))))
      (finally (registry/unregister-backend! :test/counted)
               (registry/close-run! "per-turn")))))

(deftest unknown-or-unavailable-backend-refuses-every-tool
  (doseq [backend [:test/missing :test/stub]
          :let [p (policy/resolve-policy {:sandbox/backend backend} nil "/tmp/sandbox")
                ctx (bridge/make-context {:cwd "/tmp/sandbox" :sandbox p :enabled? false})]]
    (reset! calls [])
    (is (re-find #"refused: sandbox backend unavailable"
                 (:content (bridge/execute-tool-call ctx (tool-call "bash" {:command "true"})))))
    (is (re-find #"refused: sandbox backend unavailable"
                 (:content (bridge/execute-tool-call ctx (tool-call "read_file" {:path "/tmp/sandbox/file"})))))
    (is (empty? @calls))))

(deftest policy-accepts-backend-fields-in-request
  (is (m/validate policy/Request {:sandbox/backend :test/stub :sandbox/backend-opts {:opaque [1 2]}}))
  (is (not (m/validate policy/Request {:sandbox/backend "test/stub"})))
  (is (= :bwrap (:sandbox/backend (policy/resolve-policy true nil "/tmp/sandbox")))))

(deftest run-exit-closes-the-backend-before-reaping
  (reset! calls [])
  (let [run-id "lifecycle-run"
        loop (bba/make-bb-agentic-loop
              {:agent-id "sandbox-lifecycle" :task "test" :stall-ms 0
               :ling-reap-run-id run-id :chat-points? false
               :llm-fn (fn [_ _]
                         (bridge/make-context
                          {:cwd "/tmp/sandbox"
                           :sandbox (policy/resolve-policy {:sandbox/backend :test/stub} nil "/tmp/sandbox")
                           :enabled? true :run-id run-id})
                         {:content "done"})
               :reap-fn (fn [_] (swap! calls conj [:reap]))
               :shout-fn (fn [_ _ _] nil)})]
    (agentic/start! loop {})
    (agentic/collect-response! loop {:timeout-ms 5000})
    (is (= [[:close] [:reap]] @calls))))

(deftest failing-constructor-and-allowlisted-delegation-stay-closed
  (registry/register-backend! :test/broken (fn [_ _] (throw (ex-info "broken" {}))))
  (try
    (let [p (policy/resolve-policy {:sandbox/backend :test/broken
                                    :sandbox/allow-tools ["memory"]} nil "/tmp/sandbox")
          ctx (bridge/make-context {:cwd "/tmp/sandbox" :sandbox p})]
      (is (not (port/available? (:sandbox-runner ctx))))
      (is (re-find #"refused: sandbox backend unavailable"
                   (:content (bridge/execute-tool-call ctx (tool-call "memory" {:command "search"}))))))
    (finally (registry/unregister-backend! :test/broken))))