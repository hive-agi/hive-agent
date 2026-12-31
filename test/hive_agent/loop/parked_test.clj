(ns hive-agent.loop.parked-test
  "A run that PARKS: it calls the park tool, ends at once with no further LLM
   call, is announced :parked (not a failure, not a completion), is never
   recycled or retried, stays resumable at its chat-point tip, and a resume
   with a new prompt continues it. One test per consumer of the terminal set."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.events.handlers :as handlers]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.loop.schema :as lschema]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.otel :as otel]
            [hive-agent.sixth-sense.pulse :as pulse]
            [hive-agent.swarm.hivemind.event-registry :as reg]
            [hive-agent.swarm.ling-wave :as wave]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.definitions :as defs]
            [hive-agent.tools.profiles :as profiles]
            [hive-agent.test-support.ungated :as ungated]))

(clojure.test/use-fixtures :once ungated/without-grant-gate)

(def ^:private tool-call
  {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]})

(defn- parking-llm
  "An llm-fn that parks on its SECOND call and records every call-state."
  [calls park*]
  (fn [_ctx state]
    (swap! calls conj state)
    (case (count @calls)
      1 tool-call
      2 (do (reset! park* {:awaiter-id "aw-1"}) tool-call)
      {:content "should never be asked"})))

(deftest the-kernel-ends-a-parked-run-with-no-further-call
  (let [park* (atom nil)
        calls (atom [])
        out   (bb-ling/run-bb-ling {:task "t" :llm-fn (parking-llm calls park*)
                                    :max-turns 50 :park park*})]
    (is (= :outcome/parked (:adt/variant out)))
    (is (= "aw-1" (:awaiter-id out)))
    (is (= 2 (count @calls)) "no LLM call after the park: it spends nothing while it waits")
    (is (= 2 (:turns out)))
    (is (= 2 (:tool-calls-made out)))))

(deftest a-run-without-a-park-cell-is-unchanged
  (let [n   (atom 0)
        out (bb-ling/run-bb-ling {:task "t" :max-turns 50
                                  :llm-fn (fn [_ _] (if (< (swap! n inc) 3) tool-call {:content "ok"}))})]
    (is (= :outcome/completed (:adt/variant out)))))

(deftest exit-signal-knows-parked
  (is (contains? xs/terminal-events :parked))
  (is (not (contains? xs/failure-events :parked)))
  (is (= :parked (xs/exit-event {:termination :parked})))
  (is (= :parked (xs/exit-event {:termination "parked"})) "the JSON spelling")
  (is (= :parked (xs/result->termination {:parked? true})))
  (is (every? xs/terminal-events (vals xs/termination->event))))

(deftest a-parked-end-is-its-own-class
  (let [finished (spawn/finished-run {:parked? true :awaiter-id "aw-1"
                                      :chat-point {:run-id "cp-9"}}
                                     {:parent-id "coord"} "/w")]
    (is (= :parked (spawn/end-class {:termination :parked})))
    (is (= :parked (spawn/end-class finished)))
    (is (not (spawn/recyclable-end? finished)) "a dispatch never restarts a parked ling")
    (is (= :idle (spawn/ended-slave-status finished)) "not :error: it did not fail")
    (testing "the finished record carries what a resume needs"
      (is (= "cp-9" (:run-id finished)))
      (is (= "aw-1" (:awaiter-id finished)))
      (is (= :parked (:termination finished)))))
  (testing "the other classes are untouched"
    (is (= :clean (spawn/end-class {:termination :completed})))
    (is (= :clean (spawn/end-class {:termination :max-turns})))
    (is (= :failed (spawn/end-class {:termination :error})))
    (is (= :killed (spawn/end-class {:termination :aborted :killed-by :coordinator})))))

(deftest a-parked-result-is-a-completed-event-not-a-failed-one
  (let [{:keys [event-type payload]} (spawn/spawn-event-payload
                                      "ling-1" {:parked? true :awaiter-id "aw-1" :turns 2} {})]
    (is (= :spawn/completed event-type) "a park is not announced on the failure path")
    (is (= :parked (:termination payload)))
    (is (not (spawn/killed? {:parked? true})))
    (is (not (spawn/retryable-abort? {:parked? true :tool-calls-made 0})))))

(deftest the-registry-registers-parked-as-an-idle-terminal-event
  (is (reg/terminal? :parked))
  (is (= :idle (reg/slave-status :parked)))
  (is (reg/valid-transition? :progress :parked)))

(def ^:private completed-effects (var-get #'handlers/spawn-completed-effects))

(deftest the-exit-shout-says-parked-and-names-the-awaiter
  (let [{:keys [payload]} (spawn/spawn-event-payload
                           "ling-1" {:parked? true :awaiter-id "aw-1" :turns 2
                                     :ling-run-id "run-7"} {:parent-id "coord"})
        s (:hivemind/shout (completed-effects payload))]
    (is (= :parked (:event-type s)))
    (is (= "aw-1" (get-in s [:data :awaiter-id])))
    (is (= "run-7" (get-in s [:data :run-id])))
    (is (= :parked (get-in s [:data :termination])))
    (is (re-find #"^Parked awaiting aw-1" (:message s)))))

(deftest sixth-sense-perceives-parked-as-its-own-terminal-class
  (let [shout {:agent-id "ling-1" :event-type :parked :message "Parked awaiting aw-1"
               :data {:termination :parked :awaiter-id "aw-1" :run-id "run-7"
                      :parent-id "coord" :project-id "p"}}
        sense (core/perceive (classes/registry) nil shout 1000)]
    (is (= :sense/parked (:sense/class sense)))
    (is (true? (:sense/terminal? sense)))
    (is (not= :sense/completed (:sense/class sense)) "a parent must not read it as completed")
    (is (= "aw-1" (get-in sense [:sense/detail :awaiter-id])))
    (is (= "run-7" (get-in sense [:sense/detail :run-id])))
    (testing "a :completed shout is still :sense/completed"
      (is (= :sense/completed
             (:sense/class (core/perceive (classes/registry) nil
                                          (assoc shout :event-type :completed
                                                 :data {:termination :completed}) 1000)))))
    (testing "the pulse ends the ling's beat on a park"
      (is (= :ended (get-in (pulse/beat {} "ling-1" shout sense 1000) ["ling-1" :beat/state]))))))

(deftest otel-does-not-mark-a-park-as-an-error
  (let [span (otel/invoke-agent-span {:agent-id "l"} {:termination :parked})]
    (is (= "OK" (:status span)))
    (is (not (contains? (:attributes span) "error.type")))))

(deftest a-parked-wave-member-is-parked-not-done
  (is (= :parked (:status (wave/member-status {:ling-id "m1"} nil
                                              {:status :completed :termination :parked}))))
  (is (= :done (:status (wave/member-status {:ling-id "m1"} nil
                                            {:status :completed :termination :completed})))))

(deftest the-result-schema-and-session-state-know-parked
  (is (contains? lschema/outcome-discriminators :parked?))
  (is (not (lschema/clean-completion? {:parked? true})))
  (is (= :session/done (bba/outcome->session-kw :outcome/parked)))
  (is (= (set (keys bba/outcome->session)) (:variants outcomes/LoopOutcome))))

(deftest the-park-tool-is-offered-and-dispatched
  (is (contains? (defs/tool-names) "park"))
  (is (contains? (bridge/available-tools) "park"))
  (is (contains? (profiles/profile-tools :base) "park")))

(deftest the-park-tool-records-the-awaiter-on-the-park-cell
  (let [park* (atom nil)
        ctx   (bridge/make-context {:agent-id "l" :ling-id "l" :park park* :run-id "run-1"})
        res   (with-redefs [bridge/host-awaiter-lookup
                            (constantly (fn [_] {:status :pending :owner {:ling-id "l"}}))]
                (bridge/execute-tool-call
                 ctx {:id "c1" :function {:name "park"
                                          :arguments "{\"awaiter_id\": \"aw-1\", \"reason\": \"wait\"}"}}))]
    (is (= {:awaiter-id "aw-1" :reason "wait"} @park*))
    (is (re-find #"Parked on awaiter aw-1" (:content res)))
    (is (re-find #"run id run-1" (:content res)))))

(def ^:private park-call
  {:tool_calls [{:id "p1" :type "function"
                 :function {:name "park" :arguments "{\"awaiter_id\": \"aw-1\"}"}}]})

(defn- run-factory-loop
  "Start a loop from the real bb factory over a scripted provider, collect it."
  [store provider ling-id cfg shouts]
  (let [loop ((bba/make-bb-loop-factory {:provider provider})
              ling-id (merge {:task "wait for aw-1" :chat-point-store store :stall-ms 0
                              :max-turns 20 :tool-preset "default"
                              :shout-fn (fn [a e d] (swap! shouts conj [a e d]) nil)}
                             cfg))]
    (agentic/start! loop {})
    [loop (agentic/collect-response! loop {:timeout-ms 10000})]))

(deftest a-parked-run-spends-nothing-more-and-a-resume-continues-it
  (let [store    (cp/memory-store)
        provider (bb-provider/->echo [park-call {:content "resumed and finished"}])
        shouts   (atom [])
        [loop result] (with-redefs [bridge/host-awaiter-lookup
                                    (constantly (fn [_] {:status :pending :owner {:ling-id "park-1"}}))]
                        (run-factory-loop store provider "park-1" {} shouts))
        run-id   (get-in result [:chat-point :run-id])
        terms    (filterv (comp xs/terminal-events second) @shouts)]
    (testing "the run ended parked, with the awaiter recorded"
      (is (= :outcome/parked (:outcome-variant result)))
      (is (true? (:parked? result)))
      (is (= "aw-1" (:awaiter-id result))))
    (testing "no further token spent: the scripted second reply was never asked for"
      (is (= [{:content "resumed and finished"}] @(:script-atom provider))))
    (testing "announced once, :parked, naming the run and the awaiter; not a failure"
      (is (= 1 (count terms)))
      (let [[_ ev data] (first terms)]
        (is (= :parked ev))
        (is (= "aw-1" (:awaiter-id data)))
        (is (= :parked (:termination data)))
        (is (= run-id (:run-id data)))))
    (testing "the session ended done, never errored"
      (is (= :session/done (:adt/variant (agentic/session-state loop)))))
    (testing "the chat-point run is resumable at the tip, the park's tool result recorded"
      (is (true? (get-in result [:chat-point :resumable?])))
      (is (string? run-id))
      (let [h (cp/history store run-id)]
        (is (= "tool" (:role (peek h))) "the tip is the answered park call")))
    (testing "a resume at the tip with a new prompt continues the run"
      (let [shouts2 (atom [])
            [_ resumed] (run-factory-loop store provider "park-1-resumed"
                                          {:resume {:run-id run-id :prompt "event fired: payload X"}}
                                          shouts2)]
        (is (= :outcome/completed (:outcome-variant resumed)))
        (is (= "resumed and finished" (:result resumed)))
        (is (= run-id (get-in resumed [:chat-point :parent :run-id])))
        (is (= :completed (first (keep (fn [[_ e _]] (when (xs/terminal-events e) e)) @shouts2))))))))

(deftest the-park-tool-refuses-a-blank-awaiter-and-a-missing-cell
  (let [park* (atom nil)
        run   (fn [ctx args]
                (:content (bridge/execute-tool-call
                           ctx {:id "c" :function {:name "park" :arguments args}})))]
    (is (re-find #"awaiter_id is required"
                 (run (bridge/make-context {:agent-id "l" :park park*}) "{\"awaiter_id\": \"  \"}")))
    (is (nil? @park*) "a refused park leaves the run going")
    (is (re-find #"cannot be parked"
                 (run (bridge/make-context {:agent-id "l"}) "{\"awaiter_id\": \"a\"}")))))
