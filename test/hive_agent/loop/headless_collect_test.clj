(ns hive-agent.loop.headless-collect-test
  "Integration tests: headless dispatch → event journal → collect roundtrip.

   Owned here (hive-agent) because this is where the flow originates:
     headless-adapter writes to journal  (hive-agent)
     collect reads from journal          (hive-mcp)

   hive-mcp should not know about headless agents — tests that live in
   hive-mcp and simulate headless dispatch are leaky (wrong direction).

   Strategy: mock IAgenticLoop so tests run without real LLM calls."
  (:require [clojure.test                     :refer [deftest is testing use-fixtures]]
            [clojure.data.json                :as json]
            [clojure.test.check.generators    :as gen]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.events.bridge    :as loop-events]
            [hive-agent.events.builders       :as builders]
            [hive-agent.events.handlers       :as handlers]
            [hive-agent.sixth-sense.core      :as sense]
            [hive-spi.addon.headless         :as headless]
            [hive-contracts.agent.ports      :as agentic]
            [hive-contracts.agent.session-state     :as ss]
            [hive-mcp.tools.swarm.channel     :as channel]
            [hive-mcp.tools.swarm.collect     :as collect]
            [hive-mcp.tools.swarm.core        :as swarm-core]
            [hive-test.properties             :refer [defprop-total]]
            [hive-test.resource-assertions    :refer [assert-thread-count-stable]]
            [hive-agent.loop.spawn            :as spawn]
            [hive-mcp.swarm.datascript.lings]
            [hive-agent.loop.await-test :as wait]))

;; =============================================================================
;; Mock IAgenticLoop — synchronous, deterministic, no LLM calls
;; =============================================================================

(defn- mock-loop
  "IAgenticLoop that immediately yields `result-map` on collect-response!.
   Starts in :session/idle; transitions to :session/done on start!."
  [result-map]
  (let [state (atom (ss/agent-session-state :session/idle))]
    (reify agentic/IAgenticLoop
      (session-state     [_]       @state)
      (start!            [_ _cfg]  (reset! state (ss/agent-session-state :session/done)) {:session-id "mock"})
      (send-message!     [_ _msg]  (reset! state (ss/agent-session-state :session/done)))
      (collect-response! [_ _opts] result-map)
      (abort!            [_]       (reset! state (ss/agent-session-state :session/aborted)) {:aborted? true})
      (cost              [_]       {:total-cost-usd 0.0 :turns 1})
      (transcript        [_]       []))))

(defn- throwing-loop
  "IAgenticLoop whose start! always throws, simulating a fatal loop error."
  []
  (let [state (atom (ss/agent-session-state :session/idle))]
    (reify agentic/IAgenticLoop
      (session-state     [_]       @state)
      (start!            [_ _cfg]  (throw (ex-info "mock-boom" {:reason :simulated})))
      (send-message!     [_ _msg]  nil)
      (collect-response! [_ _opts] nil)
      (abort!            [_]       {:aborted? true})
      (cost              [_]       {:total-cost-usd 0.0 :turns 0})
      (transcript        [_]       []))))

(defn- mock-backend
  "Create an IHeadlessBackend wrapping a single loop instance."
  [loop]
  (adapter/make-agentic-loop-backend
   (fn [_ling-id _cfg] loop)
   :mock-backend
   #{}))

(defn- mock-ctx [ling-id]
  {:id ling-id :cwd "/tmp" :model "mock" :spawn-mode :headless})

(defn- fresh-task-id [] (str "hc-" (java.util.UUID/randomUUID)))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn reset-journal [f]
  (channel/clear-event-journal!)
  (f)
  (channel/clear-event-journal!))

(use-fixtures :each reset-journal)

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- collect-no-emacs [tid timeout-ms]
  (with-redefs [swarm-core/swarm-addon-available? (constantly false)]
    (collect/handle-swarm-collect {:task_id tid :timeout_ms timeout-ms})))

(defn- parse-body [result]
  (json/read-str (:text result) :key-fn keyword))

;; =============================================================================
;; Core integration: dispatch → journal → collect
;; =============================================================================

(deftest test-completed-result-surfaced-via-collect
  (testing "Completed agentic result surfaces via collect after async future"
    (let [ling-id "ling-ok"
          tid     (fresh-task-id)
          backend (mock-backend (mock-loop {:result "HEADLESS-OK"}))
          ctx     (mock-ctx ling-id)]
      ;; The host records every id it hands out before dispatching; this
      ;; test dispatches directly, so it records the id the same way.
      (channel/record-dispatched-task! tid)
      ;; Spawn without a task so loop stays :idle for the dispatch
      (headless/headless-spawn! backend ctx {})
      (let [dispatch (headless/headless-dispatch! backend ctx
                                                  {:task       "go"
                                                   :task-id    tid
                                                   :timeout-ms 5000})]
        (is (true?  (:dispatched dispatch)) "dispatch returns async flag")
        (is (= tid  (:task-id dispatch))    "dispatch echoes task-id")
        ;; Wait on the journal entry (state), never on a duration.
        (wait/await-until (str "journal entry for " tid)
                          #(channel/check-event-journal tid))
        (let [body (parse-body (collect-no-emacs tid 15000))]
          (is (= "completed"   (:status body)))
          (is (= "HEADLESS-OK" (:result body))))))))

(deftest test-failed-result-surfaced-via-collect
  (testing "Fatal loop error surfaces as failed status in journal"
    (let [ling-id "ling-err"
          tid     (fresh-task-id)
          backend (mock-backend (throwing-loop))
          ctx     (mock-ctx ling-id)]
      (channel/record-dispatched-task! tid)
      (headless/headless-spawn! backend ctx {})
      (headless/headless-dispatch! backend ctx {:task       "boom"
                                                :task-id    tid
                                                :timeout-ms 2000})
      ;; Wait on the journal entry (state), never on a duration.
      (wait/await-until (str "journal entry for " tid)
                        #(channel/check-event-journal tid))
      (let [body (parse-body (collect-no-emacs tid 15000))]
        (is (= "failed" (:status body)) "exception maps to failed status")))))

(deftest a-spawn-with-a-task-is-collectable-by-task-and-by-agent
  ;; an earlier bug report: a ling spawned WITH a task (every wave
  ;; member) never passed through the host dispatch, so no task id was
  ;; recorded: `agent collect agent_id=X` answered "No dispatched task
  ;; recorded" and a task id collect answered unknown, both while the ling
  ;; ran and after it finished.
  (let [ling-id (str "ling-spawn-task-" (java.util.UUID/randomUUID))
        rows    (atom [])
        backend (mock-backend (mock-loop {:result "SPAWN-TASK-OK"}))]
    (with-redefs [hive-mcp.swarm.datascript.lings/add-task!
                  (fn [tid sid opts] (swap! rows conj {:task/id tid :slave-id sid :opts opts}) {})]
      (headless/headless-spawn! backend (mock-ctx ling-id) {:task "go" :first-turn-grace-ms 0}))
    (let [[row & more] @rows
          tid          (:task/id row)]
      (is (and row (empty? more)) "one task row is recorded for the spawn")
      (is (= ling-id (:slave-id row)) "the row belongs to the spawned ling")
      (is (= "go" (get-in row [:opts :prompt])))
      (is (channel/dispatched-task? tid) "the id is registered before the run ends")
      (wait/await-until (str "journal entry for " tid)
                        #(channel/check-event-journal tid))
      (let [body (parse-body (collect-no-emacs tid 5000))]
        (is (= "completed" (:status body)))
        (is (= "SPAWN-TASK-OK" (:result body)))))))

(defn- gated-loop
  "IAgenticLoop whose run stays live until GATE is delivered, then yields
   `result-map` on collect-response!."
  [gate result-map]
  (let [state (atom (ss/agent-session-state :session/idle))]
    (reify agentic/IAgenticLoop
      (session-state     [_]       @state)
      (start!            [_ _cfg]  (reset! state (ss/agent-session-state :session/running)) {:session-id "gated"})
      (send-message!     [_ _msg]  nil)
      (collect-response! [_ _opts] @gate
                                   (reset! state (ss/agent-session-state :session/done))
                                   result-map)
      (abort!            [_]       (reset! state (ss/agent-session-state :session/aborted)) {:aborted? true})
      (cost              [_]       {:total-cost-usd 0.0 :turns 1})
      (transcript        [_]       []))))

(defn- recording-backend
  "An IHeadlessBackend over LOOP that records, in CONFIGS, the config each
   spawn builds its loop from."
  [loop configs]
  (adapter/make-agentic-loop-backend
   (fn [_ling-id cfg] (swap! configs conj cfg) loop)
   :mock-backend
   #{}))

(deftest a-spawn-whose-start-throws-is-collected-as-failed-at-once
  ;; The task id is registered before the run starts. A start that throws
  ;; leaves no monitor, so the registered id used to be polled to the collect
  ;; timeout. The run starter is stubbed through its port (IAgenticLoop).
  (let [ling-id (str "ling-start-throws-" (java.util.UUID/randomUUID))
        tid     (fresh-task-id)
        backend (mock-backend (throwing-loop))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"mock-boom"
                          (headless/headless-spawn! backend (mock-ctx ling-id)
                                                    {:task "go" :task-id tid
                                                     :first-turn-grace-ms 0}))
        "the spawn still throws the start's own error")
    (let [ev (channel/check-event-journal tid)]
      (is (= "failed" (:status ev)) "the terminal outcome is recorded with the throw")
      (is (re-find #"mock-boom" (str (:error ev))))
      (is (= ling-id (:slave-id ev))))
    (let [body (parse-body (collect/handle-swarm-collect {:task_id tid :timeout_ms 60000}))]
      (is (= "failed" (:status body)) "collect answers instead of waiting out its timeout")
      (is (< (:elapsed_ms body) 5000)))))

(deftest a-respawn-for-the-same-card-is-not-answered-with-the-earlier-attempt
  ;; A kanban id used to stand in for the task id, and the journal keeps an
  ;; entry for an hour: collect for a second ling spawned on the same card
  ;; returned the first attempt's result at once.
  (let [card     (str "kb-" (java.util.UUID/randomUUID))
        opts     {:task "go" :kanban-task-id card :first-turn-grace-ms 0}
        configs  (atom [])
        gate     (promise)
        first!   (recording-backend (mock-loop {:result "ATTEMPT-1"}) configs)
        second!  (recording-backend (gated-loop gate {:result "ATTEMPT-2"}) configs)]
    (headless/headless-spawn! first! (mock-ctx (str "a1-" (java.util.UUID/randomUUID))) opts)
    (let [tid-1 (:task-id (first @configs))]
      (wait/await-until (str "journal entry for " tid-1)
                        #(channel/check-event-journal tid-1))
      (is (= "ATTEMPT-1" (:result (channel/check-event-journal tid-1))))
      (headless/headless-spawn! second! (mock-ctx (str "a2-" (java.util.UUID/randomUUID))) opts)
      (let [tid-2 (:task-id (second @configs))]
        (try
          (is (= [card card] (mapv :kanban-task-id @configs)) "both attempts serve the card")
          (is (not-any? #{card} [tid-1 tid-2]) "the card id is not the task id")
          (is (not= tid-1 tid-2) "each attempt has its own task id")
          (is (nil? (channel/check-event-journal card)) "no result is filed under the card id")
          (is (channel/dispatched-task? tid-2) "the new attempt is registered")
          (is (nil? (channel/check-event-journal tid-2))
              "the running attempt has no result yet: collect waits for it")
          (finally (deliver gate true)))
        (wait/await-until (str "journal entry for " tid-2)
                          #(channel/check-event-journal tid-2))
        (let [body (parse-body (collect/handle-swarm-collect {:task_id tid-2 :timeout_ms 60000}))]
          (is (= "completed" (:status body)))
          (is (= "ATTEMPT-2" (:result body))))))))

(deftest a-spawn-keeps-a-task-id-it-was-given
  (is (= "task-7-l" (spawn/spawn-task-id "l" {} {:task "t" :kanban-task-id "kb-1"} 7))
      "a kanban id is not the task id of a spawn")
  (is (= "t-9" (spawn/spawn-task-id "l" {} {:task "t" :task-id "t-9" :kanban-task-id "kb-1"} 7)))
  (is (= "t-ctx" (spawn/spawn-task-id "l" {:task-id "t-ctx"} {:task "t"} 7)))
  (is (= "task-7-abcdefgh" (spawn/spawn-task-id "abcdefghijk" {} {:task "t"} 7)))
  (is (nil? (spawn/spawn-task-id "l" {} {} 7)) "a spawn without a task serves none"))

(deftest the-journal-write-runs-before-the-exit-shout
  ;; Effects run in map order. The hivemind shout can take seconds (a slow or
  ;; absent host), and a journal write queued behind it is what collect saw
  ;; as "timeout": the entry was written, only late.
  (doseq [[label handler] [["dispatch-failed" @#'handlers/handle-headless-dispatch-failed]
                           ["dispatch-completed" @#'handlers/handle-headless-dispatch-completed]]]
    (let [fx (handler {} [:ignored {:agent-id "ling" :task-id "t" :turns 1 :tool-calls 0
                                    :error-message "boom" :result {:result "ok"}}])]
      (is (= :journal/record-task-result (first (keys fx)))
          (str label ": the journal write is the first effect")))))

(deftest a-dispatch-throw-names-its-error-in-the-sense-detail
  (let [payload* (promise)
        backend  (mock-backend (throwing-loop))
        ctx      (mock-ctx "ling-dispatch-error")]
    (with-redefs [loop-events/dispatch-failed! (fn [payload] (deliver payload* payload))]
      (headless/headless-spawn! backend ctx {})
      (headless/headless-dispatch! backend ctx {:task "boom" :task-id "task-error"
                                                :timeout-ms 2000})
      (let [payload (deref payload* 5000 nil)
            event   (builders/headless-dispatch-failed payload)
            shout   (:hivemind/shout (@#'handlers/handle-headless-dispatch-failed {} event))
            hopped  (json/read-str (json/write-str shout) :key-fn keyword)
            heard   (sense/perceive hopped sense/open-receptor)]
        (is (some? payload) "dispatch failure was announced")
        (is (= :dispatch-failed (:error/type payload)))
        (is (= :error (:event-type shout)))
        (is (= "dispatch-failed" (get-in hopped [:data :error-type])))
        (is (= :dispatch-failed (get-in heard [:sense/detail :error/type])))
        (is (= "dispatch-failed" (get-in (sense/sense->wire heard) ["detail" "error-type"])))))))

(deftest a-spawn-monitor-throw-names-its-error-in-the-sense-detail
  (let [payload* (promise)
        loop     (reify agentic/IAgenticLoop
                   (session-state [_] (ss/agent-session-state :session/running))
                   (start! [_ _] {:session-id "monitor"})
                   (send-message! [_ _] nil)
                   (collect-response! [_ _] (throw (ex-info "monitor broke" {})))
                   (abort! [_] {:aborted? true})
                   (cost [_] {:total-cost-usd 0.0 :turns 0})
                   (transcript [_] []))
        backend  (mock-backend loop)]
    (with-redefs [loop-events/spawn-failed! (fn [payload] (deliver payload* payload))]
      (headless/headless-spawn! backend (mock-ctx "ling-monitor-error") {:task "go"})
      (let [payload (deref payload* 5000 nil)
            event   (builders/headless-spawn-failed payload)
            shout   (:hivemind/shout (@#'handlers/handle-headless-spawn-failed {} event))
            hopped  (json/read-str (json/write-str shout) :key-fn keyword)
            heard   (sense/perceive hopped sense/open-receptor)]
        (is (some? payload) "monitor failure was announced")
        (is (= :monitor-failed (:error/type payload)))
        (is (= :error (:event-type shout)))
        (is (= "monitor-failed" (get-in hopped [:data :error-type])))
        (is (= :monitor-failed (get-in heard [:sense/detail :error/type])))))))

(deftest test-collect-of-undispatched-id-fails-fast
  (testing "an id that was never dispatched fails at once instead of waiting out the timeout"
    (let [body (parse-body (collect-no-emacs "nonexistent-tid-xyz" 5000))]
      (is (= "error" (:status body)))
      (is (< (:elapsed_ms body) 5000))))
  (testing "a dispatched id whose result is never written times out"
    (let [tid (fresh-task-id)]
      (channel/record-dispatched-task! tid)
      (is (= "timeout" (:status (parse-body (collect-no-emacs tid 100))))))))

(deftest test-dispatch-without-task-id-is-safe
  (testing "headless-dispatch! with nil task-id does not throw"
    (let [ling-id "ling-notid"
          backend (mock-backend (mock-loop {:result "ok"}))
          ctx     (mock-ctx ling-id)]
      (headless/headless-spawn! backend ctx {})
      ;; task-id absent — publish-to-journal! should be a no-op
      (is (map? (headless/headless-dispatch! backend ctx
                                             {:task "x" :timeout-ms 500}))))))

;; =============================================================================
;; Thread stability — future dispatch must not leak threads
;; =============================================================================

(deftest test-dispatch-no-thread-leak
  (testing "Repeated spawn + headless-dispatch! fire-and-forget leaves thread count stable"
    (let [ling-id "ling-thread"
          backend (adapter/make-agentic-loop-backend
                   (fn [_ling-id _cfg] (mock-loop {:result "done"}))
                   :mock-backend
                   #{})
          ctx     (mock-ctx ling-id)]
      (assert-thread-count-stable 5
                                  (dotimes [_ 5]
                                    (let [tid (fresh-task-id)]
                                      ;; Each dispatched run ends, and a dispatch to a
                                      ;; finished run is refused, so every round
                                      ;; re-spawns the name first.
                                      (headless/headless-spawn! backend ctx {})
                                      (headless/headless-dispatch! backend ctx
                                                                   {:task       "x"
                                                                    :task-id    tid
                                                                    :timeout-ms 500})
                                      (wait/await-until (str "journal completion for " tid)
                                                        #(channel/check-event-journal tid))))))))

;; =============================================================================
;; Property: collect is total — never throws for any task-id (no Emacs)
;; =============================================================================

(defprop-total
  prop-collect-total-no-emacs
  (fn [tid]
    (with-redefs [swarm-core/swarm-addon-available? (constantly false)]
      (collect/handle-swarm-collect {:task_id tid :timeout_ms 50})))
  (gen/one-of [gen/string-alphanumeric
               (gen/return "")
               (gen/fmap str gen/small-integer)])
  {:num-tests 50 :pred map?})
