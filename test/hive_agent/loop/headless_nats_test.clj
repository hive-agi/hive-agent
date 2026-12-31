(ns hive-agent.loop.headless-nats-test
  "Crossover tests: headless adapter → NATS backbone → hivemind piggyback.

   Tests the integration chain:
     headless-dispatch! (hive-agent)
       → publish-to-backbone! (hive-agent → hive-mcp bridge)
         → IEventBackbone publish! (protocol)
           → subscriber auto-shout (bridge → hivemind)

   Uses:
   - hive-test properties (totality, roundtrip)
   - hive-test generators (context identity, core)
   - hive-test resource assertions (thread stability)
   - hive-dsl result (error handling in adapter)
   - hive-dsl context identity (channel key derivation)
   - Mock IEventBackbone (captures published events)"
  (:require [clojure.test                          :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators         :as gen]
            [clojure.test.check.properties         :as prop]
            [clojure.test.check.clojure-test       :refer [defspec]]
            [hive-agent.loop.headless-adapter       :as adapter]
            [hive-spi.addon.headless               :as headless]
            [hive-contracts.agent.ports            :as agentic]
            [hive-contracts.agent.session-state           :as ss]
            [hive-mcp.nats.bridge                   :as bridge]
            [hive-mcp.protocols.event-backbone      :as eb]
            [hive-mcp.tools.swarm.channel           :as channel]
            [hive-dsl.result                        :as r]
            [malli.core                             :as m]
            [hive-agent.events.schema               :as eschema]
            [hive-dsl.context.identity              :as ctx-id]
            [hive-test.properties                   :refer [defprop-total defprop-roundtrip]]
            [hive-test.generators.core              :as gen-core]
            [hive-test.generators.context-identity  :as gen-ctx]
            [hive-test.resource-assertions          :refer [assert-thread-count-stable
                                                            with-resource-accounting]]
            [hive-agent.loop.await-test :as wait]))

;; =============================================================================
;; Mock IEventBackbone — captures published events for assertion
;; =============================================================================

(defn make-mock-backbone
  "IEventBackbone that captures all published events into an atom.
   Returns [backbone, published-atom] where published-atom is a vector
   of {:subject s :payload p} maps."
  []
  (let [published (atom [])
        subs      (atom {})]
    [(reify eb/IEventBackbone
       (backbone-id [_] :mock)
       (connected? [_] true)
       (publish! [_ subject payload]
         (swap! published conj {:subject subject :payload payload})
         ;; Fire any matching subscriber handlers (for subscriber tests)
         (doseq [[sub-pattern handler-fn] @subs]
           (when (.startsWith subject (subs sub-pattern 0 (dec (count sub-pattern))))
             (handler-fn payload))))
       (subscribe! [_ subject handler-fn]
         (swap! subs assoc subject handler-fn)
         subject)
       (unsubscribe! [_ subject]
         (swap! subs dissoc subject)))
     published]))

;; =============================================================================
;; Mock IAgenticLoop — deterministic, no LLM calls
;; =============================================================================

(defn- mock-loop [result-map]
  (let [state (atom (ss/agent-session-state :session/idle))]
    (reify agentic/IAgenticLoop
      (session-state     [_]       @state)
      (start!            [_ _cfg]  (reset! state (ss/agent-session-state :session/done)) {:session-id "mock"})
      (send-message!     [_ _msg]  (reset! state (ss/agent-session-state :session/done)))
      (collect-response! [_ _opts] result-map)
      (abort!            [_]       (reset! state (ss/agent-session-state :session/aborted)) {:aborted? true})
      (cost              [_]       {:total-cost-usd 0.0 :turns 1})
      (transcript        [_]       []))))

(defn- failing-loop []
  (let [state (atom (ss/agent-session-state :session/idle))]
    (reify agentic/IAgenticLoop
      (session-state     [_]       @state)
      (start!            [_ _cfg]  (throw (ex-info "simulated-failure" {:reason :test})))
      (send-message!     [_ _msg]  nil)
      (collect-response! [_ _opts] nil)
      (abort!            [_]       {:aborted? true})
      (cost              [_]       {:total-cost-usd 0.0 :turns 0})
      (transcript        [_]       []))))

(defn- mock-backend [loop]
  (adapter/make-agentic-loop-backend
   (fn [_ling-id _cfg] loop)
   :mock-backend
   #{}))

(defn- mock-ctx [ling-id]
  {:id ling-id :cwd "/tmp" :model "mock" :spawn-mode :headless})

(defn- fresh-task-id [] (str "nats-" (java.util.UUID/randomUUID)))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:dynamic *mock-published* nil)

(defn with-mock-backbone [f]
  (let [[backbone published] (make-mock-backbone)
        prev-backbone (when (eb/backbone-set?) (eb/get-backbone))]
    (eb/set-backbone! backbone)
    (channel/clear-event-journal!)
    (try
      (binding [*mock-published* published]
        (f))
      (finally
        (if prev-backbone
          (eb/set-backbone! prev-backbone)
          (eb/clear-backbone!))
        (channel/clear-event-journal!)))))

(use-fixtures :each with-mock-backbone)

;; =============================================================================
;; 1. Subject Construction — Property Tests
;; =============================================================================

(defspec prop-agent-subject-contains-ling-id 100
  (prop/for-all [ling-id gen/string-alphanumeric
                 event-type (gen/elements [:completed :failed :progress])]
                (let [subject (bridge/agent-subject ling-id event-type)]
                  (and (.contains subject (str ling-id))
                       (.startsWith subject "hive.v1.agent.")
                       (.contains subject (name event-type))))))

(defspec prop-agent-wildcard-ends-with-chevron 50
  (prop/for-all [event-type (gen/elements [:completed :failed :progress])]
                (let [subject (bridge/agent-wildcard event-type)]
                  (and (.endsWith subject ".>")
                       (.startsWith subject "hive.v1.agent.")))))

(defprop-total
  prop-agent-subject-total
  (fn [[ling-id event-type]]
    (bridge/agent-subject ling-id event-type))
  (gen/tuple gen/string-alphanumeric
             (gen/elements [:completed :failed :progress]))
  {:num-tests 100 :pred string?})

;; =============================================================================
;; 2. Dispatch → Backbone Publish (crossover: hive-agent → hive-mcp)
;; =============================================================================

(deftest test-completed-dispatch-publishes-to-backbone
  (testing "Successful headless dispatch publishes :completed event to backbone"
    (let [ling-id "ling-nats-ok"
          tid     (fresh-task-id)
          backend (mock-backend (mock-loop {:result "NATS-TEST-OK"}))
          ctx     (mock-ctx ling-id)]
      (headless/headless-spawn! backend ctx {})
      (headless/headless-dispatch! backend ctx
                                   {:task "go" :task-id tid :timeout-ms 5000})
      ;; Allow future to complete
      (wait/await-until (str "completed backbone event for " tid) #(some (fn [event] (when (and (= (bridge/agent-subject ling-id :completed) (:subject event))
                                                 (channel/check-event-journal tid)) event))
                          @*mock-published*))
      (let [events @*mock-published*
            agent-events (filter #(.startsWith (:subject %) "hive.v1.agent.") events)]
        (is (pos? (count agent-events))
            "At least one agent event published to backbone")
        (let [completed (first (filter #(= (bridge/agent-subject ling-id :completed) (:subject %)) agent-events))]
          (is (some? completed) "Completed event found")
          (is (= ling-id (get-in completed [:payload :ling-id]))
              "Event carries correct ling-id")
          (is (= :completed (get-in completed [:payload :event-type]))
              "Event type is :completed"))))))

(deftest test-failed-dispatch-publishes-to-backbone
  (testing "Failed headless dispatch publishes :failed event to backbone"
    (let [ling-id "ling-nats-err"
          tid     (fresh-task-id)
          backend (mock-backend (failing-loop))
          ctx     (mock-ctx ling-id)]
      (headless/headless-spawn! backend ctx {})
      (headless/headless-dispatch! backend ctx
                                   {:task "boom" :task-id tid :timeout-ms 2000})
      (wait/await-until (str "failed backbone event for " tid) #(some (fn [event] (when (and (= (bridge/agent-subject ling-id :failed) (:subject event))
                                                 (channel/check-event-journal tid)) event))
                          @*mock-published*))
      (let [events @*mock-published*
            failed (first (filter #(= (bridge/agent-subject ling-id :failed) (:subject %)) events))]
        (is (some? failed) "Failed event published to backbone")
        (is (= ling-id (get-in failed [:payload :ling-id]))
            "Failed event carries correct ling-id")
        (testing "the whole payload conforms to the FailedAgentEvent schema"
          (is (m/validate eschema/FailedAgentEvent (:payload failed))
              (pr-str (m/explain eschema/FailedAgentEvent (:payload failed)))))
        (testing ":error? is the FLAG and :error is the MESSAGE — not synonyms"
          (is (true? (get-in failed [:payload :result :error?]))
              "sanitize-result sets the boolean flag under :error?")
          (is (string? (get-in failed [:payload :result :error]))
              "spawn-failed-effects puts the message under :error, which is what
               hive-mcp.nats.bridge/handle-agent-failed reads")
          (is (= "simulated-failure" (get-in failed [:payload :result :error])))
          (is (= :failed (get-in failed [:payload :result :status]))))))))

;; =============================================================================
;; 3. Context Identity + Channel Keys (crossover: hive-dsl → piggyback)
;; =============================================================================

(defspec prop-buffer-key-deterministic 100
  (prop/for-all [caller-id gen-ctx/gen-caller-id
                 project-scope gen-ctx/gen-project-scope]
                (= (ctx-id/make-buffer-key caller-id project-scope)
                   (ctx-id/make-buffer-key caller-id project-scope))))

(defspec prop-piggyback-agent-id-deterministic 100
  (prop/for-all [caller-id gen-ctx/gen-caller-id
                 project-scope gen-ctx/gen-project-scope]
                (= (ctx-id/make-piggyback-agent-id caller-id project-scope)
                   (ctx-id/make-piggyback-agent-id caller-id project-scope))))

(defspec prop-buffer-key-is-vector-of-2 100
  (prop/for-all [caller-id gen-ctx/gen-caller-id
                 project-scope gen-ctx/gen-project-scope]
                (let [k (ctx-id/make-buffer-key caller-id project-scope)]
                  (and (vector? k)
                       (= 2 (count k))
                       (string? (first k))
                       (string? (second k))))))

(defspec prop-parse-roundtrip-caller-id 100
  (prop/for-all [raw (gen/one-of [(gen/return nil)
                                  (gen/return "coordinator")
                                  gen/string-alphanumeric])]
                (let [parsed (ctx-id/parse-caller-id raw)]
                  (string? (ctx-id/caller-id-string parsed)))))

(defspec prop-parse-roundtrip-project-scope 100
  (prop/for-all [raw (gen/one-of [(gen/return nil)
                                  gen-ctx/gen-project-id])]
                (let [parsed (ctx-id/parse-project-scope raw)
                      s      (ctx-id/project-scope-string parsed)]
                  (or (nil? s) (string? s)))))

;; =============================================================================
;; 4. Backbone Publish is Non-Fatal (hive-dsl Result rescue)
;; =============================================================================

(deftest test-backbone-publish-non-fatal-when-no-bridge
  (testing "publish-to-backbone! with no bridge on classpath does not throw"
    ;; Clear backbone to simulate missing NATS
    (eb/clear-backbone!)
    (let [ling-id "ling-no-nats"
          tid     (fresh-task-id)
          backend (mock-backend (mock-loop {:result "ok"}))
          ctx     (mock-ctx ling-id)]
      (headless/headless-spawn! backend ctx {})
      ;; Should not throw — rescue wraps the requiring-resolve path
      (is (map? (headless/headless-dispatch! backend ctx
                                             {:task "x" :task-id tid :timeout-ms 500}))
          "Dispatch returns normally even without backbone")
      ;; The dispatch is async: let it finish inside this test's fixture, or its
      ;; completion lands on the NEXT test's mock backbone.
      (wait/await-until (str "journal completion for " tid) #(channel/check-event-journal tid)))))

;; =============================================================================
;; 5. Resource Safety — No Thread Leaks from Backbone Publish
;; =============================================================================

(deftest test-backbone-dispatch-no-thread-leak
  (testing "Repeated spawn + headless dispatch with backbone publish doesn't leak threads"
    (let [ling-id "ling-thread-nats"
          backend (adapter/make-agentic-loop-backend
                   (fn [_ling-id _cfg] (mock-loop {:result "done"}))
                   :mock-backend
                   #{})
          ctx     (mock-ctx ling-id)]
      ;; :atom-tolerance defaults to 0, and a zero tolerance over an ASYNC
      ;; dispatch measures scheduler luck rather than a leak: the 300ms sleep
      ;; is not a drain, so on a loaded box completions are still in flight
      ;; when the accounting closes and their live registry entries read as
      ;; leaked (measured 2026-09-20: growth of 3, green on a quiet box).
      ;; One in-flight entry per dispatch is the honest ceiling — it still
      ;; fails on growth that outruns the number of dispatches, which is what
      ;; an actual leak looks like.
      (with-resource-accounting {:thread-tolerance 5 :atom-tolerance 5}
        (dotimes [_ 5]
          (let [tid (fresh-task-id)]
            ;; Each dispatched run ends, and a dispatch to a finished run is
            ;; refused, so every round re-spawns the name first.
            (headless/headless-spawn! backend ctx {})
            (headless/headless-dispatch! backend ctx
                                         {:task       "x"
                                          :task-id    tid
                                          :timeout-ms 500})
            (wait/await-until (str "backbone completion for " tid) #(some (fn [event] (when (and (= (bridge/agent-subject ling-id :completed) (:subject event))
                                                       (channel/check-event-journal tid)) event))
                                @*mock-published*))))))))

;; =============================================================================
;; 6. Subject Hierarchy
;; =============================================================================

(deftest test-agent-subject-hierarchy
  (testing "Agent subjects follow the hive.v1.agent.<event>.<id> hierarchy"
    (let [lid "ling-456"]
      (is (.startsWith (bridge/agent-subject lid :completed) "hive.v1.agent."))
      (is (= 5 (count (.split (bridge/agent-subject lid :completed) "\\.")))))))
