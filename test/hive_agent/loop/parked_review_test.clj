(ns hive-agent.loop.parked-review-test
  "Review fixes for the park/wake contract: the park tool validates its
   awaiter with the host, the :parked shout carries the resume coordinates, a
   park is never announced as a completion, and the inbox of a parked run is
   kept."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.events.handlers :as handlers]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.inbox :as inbox]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.swarm.ling-wave :as wave]
            [hive-agent.tools.bridge :as bridge]
            [hive-spi.swarm.spawn-store]
            [hive-agent.llm.protocol]
            [hive-agent.test-support.ungated :as ungated]))

(clojure.test/use-fixtures :once ungated/without-grant-gate)

(defn- lookup-of [awaiters]
  (fn [id] (get awaiters id)))

(def ^:private pending {:status :pending :owner {:kind :hive-agent-run :ling-id "ling-1"}})

(deftest awaiter-refusal-asks-the-host
  (testing "no host var: refused"
    (with-redefs [bridge/host-awaiter-lookup (constantly nil)]
      (is (re-find #"no await registry" (bridge/awaiter-refusal "ling-1" "aw")))))
  (with-redefs [bridge/host-awaiter-lookup
                (constantly (lookup-of {"ok" pending
                                        "armed" (assoc pending :status :armed)
                                        "theirs" (assoc-in pending [:owner :ling-id] "other")}))]
    (is (nil? (bridge/awaiter-refusal "ling-1" "ok")))
    (is (re-find #"no awaiter typo exists" (bridge/awaiter-refusal "ling-1" "typo")))
    (is (re-find #"not :pending" (bridge/awaiter-refusal "ling-1" "armed")))
    (is (re-find #"another ling" (bridge/awaiter-refusal "ling-1" "theirs"))))
  (testing "a throwing lookup refuses"
    (with-redefs [bridge/host-awaiter-lookup (constantly (fn [_] (throw (ex-info "boom" {}))))]
      (is (re-find #"could not be read" (bridge/awaiter-refusal "ling-1" "aw"))))))

(deftest a-refused-park-keeps-the-run-alive-and-says-why
  (let [park* (atom nil)
        ctx   (bridge/make-context {:agent-id "ling-1" :ling-id "ling-1" :park park*})
        run   #(bridge/execute-tool-call
                ctx {:id "c" :function {:name "park" :arguments (str "{\"awaiter_id\": \"" % "\"}")}})]
    (with-redefs [bridge/host-awaiter-lookup (constantly (lookup-of {"ok" pending}))]
      (is (re-find #"no awaiter nope exists" (:content (run "nope"))))
      (is (nil? @park*) "a refused park leaves the park cell empty")
      (is (re-find #"Parked on awaiter ok" (:content (run "ok"))))
      (is (= "ok" (:awaiter-id @park*))))))

(deftest park-settles-the-chat-point-and-keeps-the-inbox
  (let [store (cp/memory-store)
        _     (cp/put-run! store {:run/id "r1" :run/task "t"})
        _     (cp/append-messages! store "r1" (cp/stamp 0 1 [{:role "user" :content "t"}
                                                             {:role "tool" :content "parked"}]))
        plan  {:store store :run-id "r1"}
        ib    (inbox/make)
        _     (inbox/offer! ib {:role "user" :content "nudge while parking"})
        res   (bba/settle-park {:outcome-variant :outcome/parked :parked? true :awaiter-id "aw"} plan ib)]
    (is (= :outcome/parked (:outcome-variant res)))
    (is (= 1 (:pending-messages res)))
    (is (not (inbox/open? ib)) "nothing is accepted after the park")
    (is (= "nudge while parking" (:content (peek (cp/history store "r1"))))
        "the queued message is on the chat point the resume reads")
    (testing "a result that is not a park passes through untouched"
      (let [done {:outcome-variant :outcome/completed}]
        (is (identical? done (bba/settle-park done plan (inbox/make))))))))

(deftest a-park-without-a-recorded-chat-point-is-not-announced-parked
  (let [parked {:outcome-variant :outcome/parked :parked? true :awaiter-id "aw"}]
    (testing "no plan"
      (let [res (bba/settle-park parked nil nil)]
        (is (= :outcome/error (:outcome-variant res)))
        (is (not (:parked? res)))
        (is (= :park/unresumable (:error/type res)))))
    (testing "an empty run gets a park marker, so it stays resumable"
      (let [store (cp/memory-store)
            _     (cp/put-run! store {:run/id "empty" :run/task "t"})
            res   (bba/settle-park parked {:store store :run-id "empty"} nil)
            tip   (cp/tip store "empty")]
        (is (= :outcome/parked (:outcome-variant res))
            "an empty chat point is filled with a marker, never refused")
        (is (= 1 (:seq tip)) "the task is seq 0, the marker seq 1")
        (is (= 0 (:turn tip)))
        (is (= [{:role "user" :content "t"} {:role "user" :content bba/park-marker}]
               (cp/history store "empty"))
            "the original task stays ahead of the marker")
        (is (= "empty" (:run-id tip)))))
    (testing "a store that cannot hold the marker still refuses, naming that"
      (let [store (reify hive-agent.loop.chat-point/IChatPointStore
                    (put-run! [_ r] r)
                    (get-run [_ _] {:run/id "x"})
                    (append-messages! [_ _ _] (throw (ex-info "disk full" {})))
                    (run-messages [_ _] [])
                    (list-runs [_] []))
            res   (bba/settle-park parked {:store store :run-id "x"} nil)]
        (is (= :outcome/error (:outcome-variant res)))
        (is (= :park/unresumable (:error/type res)))
        (is (re-find #"marker could not be written" (:error-message res)))))))

(deftest a-park-whose-chat-point-cannot-be-read-is-unresumable
  (let [parked {:outcome-variant :outcome/parked :parked? true :awaiter-id "aw"}
        store  (reify hive-agent.loop.chat-point/IChatPointStore
                 (put-run! [_ r] r)
                 (get-run [_ _] {:run/id "x"})
                 (append-messages! [_ _ _] nil)
                 (run-messages [_ _] (throw (ex-info "disk gone" {})))
                 (list-runs [_] []))
        ib     (inbox/make)
        _      (inbox/offer! ib {:role "user" :content "queued"})
        res    (bba/settle-park parked {:store store :run-id "x"} ib)]
    (is (not (inbox/open? ib)) "the inbox is closed before the store is read")
    (is (= :outcome/error (:outcome-variant res)))
    (is (true? (:error res)))
    (is (= :park/unresumable (:error/type res)))
    (is (not (contains? res :parked?)))
    (is (not (contains? res :awaiter-id)))
    (is (= "park refused at exit: the chat point could not be read or written: disk gone"
           (:error-message res)))
    (is (= "[PARK_UNRESUMABLE] the chat point could not be read or written: disk gone"
           (:result res)))))

(defn- recording-provider
  "An ILLMProvider that records every request and answers with `respond`."
  [requests respond]
  (reify hive-agent.llm.protocol/ILLMProvider
    (chat-completion [_ params] (swap! requests conj params) (respond params))
    (chat-completion-stream [_ _] (throw (ex-info "no streaming" {})))))

(defn- resumed-provider-input
  "The messages the first provider call of a run resumed from `run-id` sees."
  [store run-id]
  (let [seen   (atom [])
        resume ((bba/make-bb-loop-factory
                 {:provider (recording-provider seen (constantly {:role "assistant" :content "done"}))})
                "ling-resumed" {:task "resume" :chat-point-store store :stall-ms 0 :max-turns 5
                                :tool-preset "default" :resume {:run-id run-id}
                                :shout-fn (constantly nil)})]
    (agentic/start! resume {})
    (agentic/collect-response! resume {:timeout-ms 10000})
    (mapv :content (:messages (first @seen)))))

(deftest a-first-call-terminal-park-resumes-with-the-original-task
  (testing "an errored first call (rate limit) parks, and the resume reads the task"
    (let [store  (cp/memory-store)
          calls  (atom [])
          loop   ((bba/make-bb-loop-factory
                   {:provider (recording-provider
                               calls (fn [_] (throw (ex-info "rate limited"
                                                             {:status 429 :error/type :rate-limited}))))})
                  "ling-rl" {:task "THE ORIGINAL TASK" :chat-point-store store :stall-ms 0
                             :max-turns 5 :llm-retries 0 :tool-preset "default" :cwd "/tmp"
                             :rate-limit-awaiter-create (fn [_] {:id "aw-rl"})
                             :shout-fn (constantly nil)})
          _      (agentic/start! loop {})
          result (agentic/collect-response! loop {:timeout-ms 30000})
          run-id (get-in result [:chat-point :run-id])
          input  (resumed-provider-input store run-id)]
      (is (= :outcome/parked (:outcome-variant result)))
      (is (= 0 (:tool-calls-made result 0)))
      (is (= "THE ORIGINAL TASK" (first input))
          "the original task opens the resumed provider input")
      (is (some #{bba/park-marker} input))))
  (testing "a park after a zero-tool-call turn with nothing recorded resumes with the task"
    (let [store (cp/memory-store)
          _     (cp/put-run! store {:run/id "zero" :run/task "ZERO TOOL TASK"})
          ib    (inbox/make)
          _     (inbox/offer! ib {:role "user" :content "nudge"})
          res   (bba/settle-park {:outcome-variant :outcome/parked :parked? true :awaiter-id "aw"}
                                 {:store store :run-id "zero"} ib)
          input (resumed-provider-input store "zero")]
      (is (= :outcome/parked (:outcome-variant res)))
      (is (= 1 (:pending-messages res)))
      (is (= ["ZERO TOOL TASK" bba/park-marker "nudge"] (subvec input 0 3))))))

(def ^:private park-call
  {:tool_calls [{:id "p1" :type "function"
                 :function {:name "park" :arguments "{\"awaiter_id\": \"aw-1\"}"}}]})

(deftest the-parked-shout-carries-the-resume-coordinates
  (let [store  (cp/memory-store)
        shouts (atom [])
        loop   ((bba/make-bb-loop-factory {:provider (bb-provider/->echo [park-call])})
                "ling-9" {:task "wait" :chat-point-store store :stall-ms 0 :max-turns 20
                          :tool-preset "default" :parent-id "coord" :project-id "proj"
                          :task-id "t-1"
                          :shout-fn (fn [a e d] (swap! shouts conj [a e d]) nil)})]
    (with-redefs [bridge/host-awaiter-lookup
                  (constantly (lookup-of {"aw-1" (assoc-in pending [:owner :ling-id] "ling-9")}))]
      (agentic/start! loop {})
      (let [result (agentic/collect-response! loop {:timeout-ms 10000})
            [_ ev data] (first (filter #(= :parked (second %)) @shouts))]
        (is (= :outcome/parked (:outcome-variant result)))
        (is (= :parked ev))
        (is (= "aw-1" (:awaiter-id data)))
        (is (= "ling-9" (:ling-id data)))
        (is (= "coord" (:parent-id data)))
        (is (= "proj" (:project-id data)))
        (is (= "t-1" (:task-id data)))
        (is (= (get-in result [:chat-point :run-id]) (:run-id data)))
        (testing "the chat point was flushed before the shout: its tip is the park's tool result"
          (is (= "tool" (:role (peek (cp/history store (:run-id data)))))))))))

(deftest a-park-is-not-published-as-a-completion
  (let [fx (var-get #'handlers/spawn-completed-effects)
        payload (:payload (spawn/spawn-event-payload
                           "ling-1" {:parked? true :awaiter-id "aw" :turns 2 :ling-run-id "run-7"}
                           {:task-id "t" :kanban-task-id "k-1"}))
        effects (fx payload)]
    (is (= :parked (get-in effects [:nats/publish-agent-event :event-type])))
    (is (= "parked" (get-in effects [:journal/record-task-result :event :status])))
    (is (= :parked (get-in effects [:hivemind/shout :event-type])))
    (is (= "ling-1" (get-in effects [:hivemind/shout :data :ling-id])))
    (testing "a completion still publishes :completed"
      (let [done (fx (:payload (spawn/spawn-event-payload "ling-1" {:result "x" :turns 1} {:task-id "t"})))]
        (is (= :completed (get-in done [:nats/publish-agent-event :event-type])))))))

(deftest a-parked-wave-member-row-is-parked-not-done
  (is (= :parked (wave/member-row-status {:status :completed :termination :parked})))
  (is (= :done (wave/member-row-status {:status :completed :termination :completed})))
  (is (= :error (wave/member-row-status {:status :failed}))))

(deftest wave-members-take-the-real-lineage-depth
  (with-redefs [wave/spawner-depth (fn [s] (case s "deep" 2 "coord" 0 0))]
    (is (= 3 (wave/member-depth "deep")))
    (is (= 1 (wave/member-depth "coord")))
    (is (= 1 (wave/member-depth nil))))
  (testing "register-member! writes the member's row at spawner depth + 1"
    (let [rows (atom {})
          store (reify hive-spi.swarm.spawn-store/ISpawnStore
                  (add-slave! [_ id attrs] (swap! rows assoc id attrs))
                  (remove-slave! [_ id] (swap! rows dissoc id))
                  (update-slave! [_ id attrs] (swap! rows update id merge attrs))
                  (claims-for-slave [_ _] []))]
      (with-redefs [wave/spawner-depth (constantly 1)]
        (#'wave/register-member! store {:id "w-m0" :provider :venice} "w" "ling-d1")
        (is (= 2 (get-in @rows ["w-m0" :depth])))))))
