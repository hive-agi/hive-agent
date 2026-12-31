(ns hive-agent.loop.spawn-fail-fast-test
  "A provider rejection is terminal in the first turn and names its cause on
   headless status, collect and sixth-sense boundaries. Provider calls are
   an injected ILLMProvider; no network or 300s watchdog is used."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bb]
            ;; make-transparent-loop is named fully qualified below; without
            ;; this require the ns only loads when another test loaded it first.
            [hive-agent.loop.agentic]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.sixth-sense.core :as sense]
            [hive-agent.loop.exit-signal :as xs]
            [hive-contracts.agent.ports :as agentic]
            [hive-spi.addon.headless :as headless]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.events.builders :as builders]
            [hive-agent.events.handlers :as handlers]
            [hive-agent.swarm.ling-wave :as wave]
            [clojure.core.async :as async]
            [hive-agent.loop.result-snapshot :as snapshot]))

(defn- rejected-provider [calls status message]
  (reify proto/ILLMProvider
    (chat-completion [_ _]
      (swap! calls inc)
      (throw (ex-info message {:status status})))
    (chat-completion-stream [_ _]
      (throw (ex-info "stream not used" {})))))

(def failures
  {"not-found" {:status 404 :message "Kimi route not found" :type :not-found :rail :permanent}
   "auth" {:status 401 :message "Kimi token refused" :type :auth :rail :auth}
   "refusal" {:status 403 :message "provider refused request" :type :auth :rail :auth}
   "bad-request" {:status 400 :message "provider rejected model" :type :invalid-request :rail :malformed}})

(defn- failing-run [status message]
  (let [calls (atom 0)
        shouts (atom [])
        provider (rejected-provider calls status message)
        factory (bb/make-bb-loop-factory {:provider provider})
        loop (factory "fail-fast-ling"
                      {:task "probe" :model "kimi-code/k3" :provider :kimi
                       :agent-id "fail-fast-ling" :chat-points? false
                       :stall-ms 0 :max-turns 50
                       :shout-fn (fn [_ event data] (swap! shouts conj [event data]))})]
    (agentic/start! loop {})
    {:calls calls :shouts shouts :loop loop
     :result (agentic/collect-response! loop {:timeout-ms 5000})}))

(deftest provider-rejection-ends-on-first-turn
  (doseq [[kind {:keys [status message type rail]}] failures]
    (testing kind
      (let [{:keys [calls shouts loop result]} (failing-run status message)
            terminal (first (filter #(= :error (first %)) @shouts))
            data (second terminal)]
        (is (not (:timeout result)) "No five-minute never-started wait")
        (is (= 1 @calls))
        (is (= :outcome/error (:outcome-variant result)))
        (is (= :session/errored (:adt/variant (agentic/session-state loop))))
        (is (= type (:error/type result)))
        (is (= status (get-in result [:error-cause :status])))
        (is (= :kimi (get-in result [:error-cause :provider])))
        (is (= rail (:recovery/rail data)))
        (is (= status (:status data)))
        (is (= :kimi (:provider data)))
        (is (= :sense/error (:sense/class
                            (sense/perceive {:agent-id "fail-fast-ling"
                                             :event-type :error :message (:message data)
                                             :data data}
                                            sense/open-receptor))))
        (is (= 1 (count (filter #(xs/terminal-events (first %)) @shouts))))))))

(deftest headless-status-carries-cause
  (let [calls (atom 0)
        backend (adapter/make-agentic-loop-backend
                 (fn [id cfg]
                   (bb/make-bb-agentic-loop
                    (assoc cfg :agent-id id :chat-points? false :stall-ms 0
                           :shout-fn (fn [_ _ _] nil)
                           :llm-fn (bb-provider/provider->llm-fn
                                    (rejected-provider calls 404 "route missing")
                                    {:model "kimi-code/k3" :provider :kimi}
                                    nil {:agent-id id :max-retries 0}))))
                 :test-backend #{})
        ctx {:id "fail-fast-status" :model "kimi-code/k3" :provider :kimi :cwd "/tmp"}]
    (headless/headless-spawn! backend ctx {})
    (headless/headless-dispatch! backend ctx {:task "probe" :task-id "fail-fast-task"
                                              :timeout-ms 1000})
    (let [status (loop [n 0]
                   (let [st (headless/headless-status backend ctx nil)]
                     (if (or (= :not-found (:error/type st)) (>= n 500))
                       st
                       (do (Thread/sleep 10) (recur (inc n))))))]
      (is (= 1 @calls))
      (is (= :error (:slave/status status)))
      (is (= :not-found (:error/type status)))
      (is (= 404 (:status-code status)))
      (is (= :kimi (:provider status)))
      (is (.startsWith ^String (:message status) "route missing"))
      (is (.contains ^String (:message status) "model \"k3\" sent to provider kimi")))))

(deftest status-does-not-consume-the-collected-failure
  (let [failure {:error true :error/type :auth :error-message "token refused"
                 :error-cause {:provider :kimi :status 401 :recovery/rail :auth}}
        delivery (async/chan 1)
        _ (async/>!! delivery failure)
        reads (atom 0)
        loop (reify agentic/IAgenticLoop
               (start! [_ _] nil)
               (abort! [_] nil)
               (session-state [_] (hive-contracts.agent.session-state/agent-session-state :session/errored))
               (send-message! [_ _] nil)
               (collect-response! [_ _]
                 (swap! reads inc)
                 (async/poll! delivery))
               (cost [_] {:total-cost-usd 0 :turns 1})
               (transcript [_] [])
               (tool-results! [_ _] nil)
               (hooks [_] #{})
               (constrain! [_ _] nil)
               snapshot/IResultSnapshot
               (last-result [_] failure))
        backend (adapter/make-agentic-loop-backend (fn [_ _] loop) :test-backend #{})
        ctx {:id "status-then-collect" :cwd "/tmp"}]
    (headless/headless-spawn! backend ctx {})
    (let [status (headless/headless-status backend ctx nil)]
      (is (= :error (:slave/status status)))
      (is (= :auth (:error/type status)))
      (is (= 401 (:status-code status)))
      (is (zero? @reads) "Status must not invoke the consuming collect port")
      (is (= failure (agentic/collect-response! loop {:timeout-ms 0}))))))

(deftest unknown-session-is-not-backend-liveness-evidence
  (let [backend (adapter/make-agentic-loop-backend
                 (fn [_ _] (throw (ex-info "Unknown sessions must not be spawned" {})))
                 :test-backend #{})
        ds-status {:slave/id "missing" :slave/status :error
                   :ling/error-message "last run failed"}]
    (is (nil? (headless/headless-status backend {:id "missing"} ds-status))
        "A stale DataScript row is not evidence of a live backend session")))

(deftest spawn-with-task-fails-before-first-turn-completes
  (let [calls (atom 0)
        backend (adapter/make-agentic-loop-backend
                 (fn [id cfg]
                   (bb/make-bb-agentic-loop
                    (assoc cfg :agent-id id :chat-points? false :stall-ms 0
                           :shout-fn (fn [_ _ _] nil)
                           :llm-fn (bb-provider/provider->llm-fn
                                    (rejected-provider calls 401 "token refused")
                                    {:model "kimi-code/k3" :provider :kimi}
                                    nil {:agent-id id :max-retries 0}))))
                 :test-backend #{})
        ctx {:id "fail-fast-spawn-task" :model "kimi-code/k3"
             :provider :kimi :cwd "/tmp"}]
    ;; Grace 0 turns the spawn-time refusal off, so this test keeps covering
    ;; the status path of a ling whose spawn returned; the refusal itself is
    ;; covered by spawn-first-turn-refusal-test.
    (headless/headless-spawn! backend ctx {:task "probe" :task-id "task"
                                           :first-turn-grace-ms 0})
    (let [status (loop [n 0]
                   (let [st (headless/headless-status backend ctx nil)]
                     (if (or (= :auth (:error/type st)) (>= n 500))
                       st
                       (do (Thread/sleep 10) (recur (inc n))))))]
      (is (= 1 @calls))
      (is (= :error (:slave/status status)))
      (is (= :auth (:error/type status)))
      (is (= 401 (:status-code status)))
      (is (= :kimi (:provider status))))))

(deftest dispatch-exception-keeps-its-underlying-reason
  (let [results (atom {})
        priors (wave/install-completion-sink! results)
        throwing (reify agentic/IAgenticLoop
               (start! [_ _] nil)
               (abort! [_] nil)
               (session-state [_] (hive-contracts.agent.session-state/agent-session-state :session/idle))
               (send-message! [_ _] nil)
               (collect-response! [_ _]
                 (throw (ex-info "provider refused: 404 missing route"
                                 {:status 404 :provider :kimi})))
               (cost [_] {:total-cost-usd 0 :turns 0})
               (transcript [_] [])
               (tool-results! [_ _] nil)
               (hooks [_] #{})
               (constrain! [_ _] nil))
        backend (adapter/make-agentic-loop-backend (fn [_ _] throwing) :test-backend #{})
        ctx {:id "dispatch-throws" :cwd "/tmp"}]
    (try
      (headless/headless-spawn! backend ctx {})
      (headless/headless-dispatch! backend ctx {:task "probe" :task-id "task" :timeout-ms 1000})
      (let [captured (loop [n 0]
                       (let [r (get @results "dispatch-throws")]
                         (if (or r (>= n 500)) r (do (Thread/sleep 10) (recur (inc n))))))]
        (is (= :failed (:status captured)))
        (is (= "provider refused: 404 missing route" (:error-message captured)))
        (is (= :dispatch-failed (get-in captured [:failure :error/type])))
        (is (= 404 (get-in captured [:failure :status])) "ex-data :status survives the try")
        (is (= :kimi (get-in captured [:failure :provider])) "ex-data :provider survives the try"))
      (finally (wave/restore-completion-sink! priors)))))

(deftest error-status-event-preserves-cause-without-a-provider-body
  (let [reason {:error/type :not-found :http-status 404 :provider :kimi
                :recovery/rail :permanent :message "route missing"}
        event (builders/headless-status-changed
               (merge {:agent-id "ling" :status :error :backend :hive-agent} reason))
        fx (@#'handlers/handle-headless-status-changed {} event)]
    (is (= :error (get-in fx [:datascript/update-slave :status])))
    (is (= reason (select-keys (:datascript/update-slave fx) (keys reason))))
    (is (not (contains? (:datascript/update-slave fx) :body)))))

(deftest wave-status-prefers-terminal-evidence-over-stale-row
  (let [member {:ling-id "ling" :provider :kimi}
        stale {:slave/status :working :turns 0}
        outcome {:status :failed :turns 1
                 :failure {:error/type :not-found :provider :kimi
                           :status 404 :message "route missing"}}
        status (wave/member-status member stale outcome)]
    (is (= :error (:status status)))
    (is (= 1 (:turns status)))
    (is (= 404 (:status-code status)))
    (is (= (:failure outcome) (:failure status)))))

(deftest wave-status-reports-a-killed-member-as-killed
  (let [results (atom {})
        killed {:aborted? true :killed-by :coordinator :turns 1}
        event (builders/headless-dispatch-failed
               (:payload (spawn/spawn-event-payload "ling" killed {:task-id "task"})))
        sink (@#'wave/completion-handler results nil :failed)]
    (sink {} event)
    (is (= :aborted (get-in @results ["ling" :termination])))
    (is (= :killed (:status (wave/member-status {:ling-id "ling" :provider :kimi}
                                                 {:slave/status :working}
                                                 (get @results "ling"))))
        "A coordinator kill is :killed, not :error")))

(deftest failure-reason-never-carries-the-provider-body
  (let [secret "sk-FAKE-SECRET-0xDEADBEEF"
        calls (atom 0)
        provider (reify proto/ILLMProvider
                   (chat-completion [_ _]
                     (swap! calls inc)
                     (throw (ex-info "Kimi token refused"
                                     {:status 401 :body (str "{\"error\":\"" secret "\"}")})))
                   (chat-completion-stream [_ _] (throw (ex-info "stream not used" {}))))
        loop ((bb/make-bb-loop-factory {:provider provider})
              "body-ling" {:task "probe" :model "kimi-code/k3" :provider :kimi
                           :agent-id "body-ling" :chat-points? false :stall-ms 0
                           :max-turns 5 :shout-fn (fn [_ _ _] nil)})
        _ (agentic/start! loop {})
        result (agentic/collect-response! loop {:timeout-ms 5000})
        reason (spawn/failure-reason result)
        payload (:payload (spawn/spawn-event-payload "body-ling" result {:task-id "t"}))
        event (builders/headless-dispatch-failed payload)
        shout (:hivemind/shout (@#'handlers/handle-headless-dispatch-failed {} event))
        results (atom {})
        _ ((@#'wave/completion-handler results nil :failed) {} event)
        leaks? (fn [x] (clojure.string/includes? (pr-str x) secret))]
    (is (= 401 (:status reason)))
    (is (some? (:message reason)))
    (is (not (leaks? reason)) "failure-reason never includes the body")
    (is (not (leaks? (get-in shout [:data :cause]))) "the shout's cause never includes the body")
    (is (not (leaks? (get-in @results ["body-ling" :failure]))) "wave failure never includes the body")))

(deftest transparent-loop-crash-names-its-cause
  (let [loop (hive-agent.loop.agentic/make-transparent-loop
              {:task "probe", :max-turns "not-a-number", :llm-router :not-a-router})]
    (agentic/start! loop {})
    ;; 30s, not 5s: run-agent's first call loads the loop core cold, which
    ;; alone outlasted 5s, so a cold run read {:timeout true}, not the crash.
    (let [result (agentic/collect-response! loop {:timeout-ms 30000})
          reason (spawn/failure-reason result)]
      (is (:error result))
      (is (string? (:error-message result)) "the crash names itself")
      (is (= (:error-message result) (get-in result [:error-cause :message])))
      (is (string? (:message reason)) "status gets a message, not nil"))))

(deftest failed-dispatch-shout-retains-classified-cause
  (let [result {:error true :error/type :not-found
                :error-message "route missing"
                :error-cause {:provider :kimi, :status 404, :recovery/rail :permanent, :message "route missing"}}
        event (builders/headless-dispatch-failed
               (:payload (spawn/spawn-event-payload "ling" result {:task-id "task"})))
        fx (@#'handlers/handle-headless-dispatch-failed {} event)
        shout (:hivemind/shout fx)]
    (is (= :error (:event-type shout)))
    (is (= :not-found (get-in shout [:data :error/type])))
    (is (= :kimi (get-in shout [:data :provider])))
    (is (= 404 (get-in shout [:data :status])))
    (is (= "route missing" (get-in shout [:data :cause :message])))))

(deftest wave-capture-retains-provider-failure-for-collect
  (let [results (atom {})
        result {:error true :error/type :not-found
                :error-message "route missing"
                :error-cause {:provider :kimi, :status 404, :recovery/rail :permanent, :message "route missing"}}
        payload (:payload (spawn/spawn-event-payload "ling" result {:task-id "task"}))
        event (builders/headless-dispatch-failed payload)
        sink (@#'wave/completion-handler results nil :failed)]
    (sink {} event)
    (is (= :failed (get-in @results ["ling" :status])))
    (is (= {:error/type :not-found :provider :kimi :status 404
            :recovery/rail :permanent :message "route missing"}
           (get-in @results ["ling" :failure])))
    (is (= :error (:status (wave/member-status {:ling-id "ling" :provider :kimi}
                                                {:slave/status :working}
                                                (get @results "ling")))))))

(deftrifecta failed-status-projection
  hive-agent.loop.spawn/failure-reason
  {:golden-path "test/golden/spawn-failure-reason.edn"
   :cases {:not-found {:error true :error/type :not-found
                       :error-message "Kimi route not found"
                       :error-cause {:status 404 :provider :kimi :recovery/rail :permanent
                                     :message "Kimi route not found"}}
           :auth {:error true :error/type :auth :error-message "Kimi token refused"
                  :error-cause {:status 401 :provider :kimi :recovery/rail :auth
                                :message "Kimi token refused"}}}
   :gen (gen/elements [{:error true :error/type :not-found :error-message "route missing"
                        :error-cause {:status 404 :provider :kimi :message "route missing"}}
                       {:error true :error/type :auth :error-message "token refused"
                        :error-cause {:status 401 :provider :kimi :message "token refused"}}])
   :pred (fn [reason] (and (= :kimi (:provider reason))
                            (integer? (:status reason))
                            (string? (:message reason))
                            (keyword? (:error/type reason))))
   :mutations [["drop cause" (fn [_] {})]
               ["lose status" (fn [result] (dissoc (spawn/failure-reason result) :status))]]})
