(ns hive-agent.loop.spawn-test
  "Property + example tests for hive-agent.loop.spawn (L1 pure helpers).

   These tests do not require an nREPL session, network, or filesystem —
   they verify the calculations layer in isolation."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.spawn :as spawn]))

;; =============================================================================
;; resolve-kg-compress
;; =============================================================================

(deftest resolve-kg-compress-priority
  (testing "ctx wins over opts"
    (is (true?  (spawn/resolve-kg-compress {:kg-compress? true}  {:kg-compress? false})))
    (is (false? (spawn/resolve-kg-compress {:kg-compress? false} {:kg-compress? true}))))
  (testing "opts used when ctx absent"
    (is (false? (spawn/resolve-kg-compress {} {:kg-compress? false})))
    (is (true?  (spawn/resolve-kg-compress {} {:kg-compress? true}))))
  (testing "absent when neither names it: config decides (default raw), as documented"
    (is (nil? (spawn/resolve-kg-compress {} {})))
    (is (nil? (spawn/resolve-kg-compress nil nil))))
  (testing "nil treated as absent, not as false"
    (is (nil? (spawn/resolve-kg-compress {:kg-compress? nil} {})))
    (is (nil? (spawn/resolve-kg-compress {} {:kg-compress? nil})))))

(defspec resolve-kg-compress-bool-or-absent 200
  (prop/for-all [ctx-val  (gen/one-of [(gen/return nil) gen/boolean])
                 opts-val (gen/one-of [(gen/return nil) gen/boolean])]
    (let [r (spawn/resolve-kg-compress
              (when (some? ctx-val)  {:kg-compress? ctx-val})
              (when (some? opts-val) {:kg-compress? opts-val}))]
      (if (or (some? ctx-val) (some? opts-val))
        (= r (if (some? ctx-val) ctx-val opts-val))
        (nil? r)))))

(deftest build-spawn-config-leaves-context-strategy-to-config
  (testing "a spawn that names no :kg-compress? carries none, so run-agent's
            resolve-context-strategy falls through to config (raw by default)
            instead of being forced to :kg"
    (is (not (contains? (spawn/build-spawn-config {:id "x"} {} []) :kg-compress?))))
  (testing "an explicit choice still travels"
    (is (true?  (:kg-compress? (spawn/build-spawn-config {:id "x" :kg-compress? true} {} []))))
    (is (false? (:kg-compress? (spawn/build-spawn-config {:id "x"} {:kg-compress? false} []))))))


;; =============================================================================
;; build-spawn-config
;; =============================================================================

(deftest build-spawn-config-strips-nils
  (testing "nil values are dropped"
    (let [cfg (spawn/build-spawn-config
                {:id "ling-1"} {} ["fallback-a"])]
      (is (= "ling-1" (:agent-id cfg)))
      (is (= ["fallback-a"] (:fallback-models cfg)))
      (is (not (contains? cfg :kg-compress?)))
      (is (not (contains? cfg :task)))
      (is (not (contains? cfg :cwd)))
      (is (not (contains? cfg :model)))
      (is (not (contains? cfg :provider))))))

(deftest build-spawn-config-fallback-priority
  (testing "ctx :fallback-models wins"
    (let [cfg (spawn/build-spawn-config
                {:id "x" :fallback-models ["ctx-a"]}
                {:fallback-models ["opts-a"]}
                ["default-a"])]
      (is (= ["ctx-a"] (:fallback-models cfg)))))
  (testing "opts wins over default"
    (let [cfg (spawn/build-spawn-config
                {:id "x"} {:fallback-models ["opts-a"]} ["default-a"])]
      (is (= ["opts-a"] (:fallback-models cfg)))))
  (testing "default used when ctx + opts absent"
    (let [cfg (spawn/build-spawn-config {:id "x"} {} ["default-a"])]
      (is (= ["default-a"] (:fallback-models cfg))))))

(deftest build-spawn-config-key-routing
  (testing "ctx-sourced keys"
    (let [cfg (spawn/build-spawn-config
                {:id "x" :cwd "/tmp" :model "m1" :provider :openai
                 :presets ["p1"] :sliding-window-size 7}
                {} [])]
      (is (= "/tmp" (:cwd cfg)))
      (is (= "m1" (:model cfg)))
      (is (= :openai (:provider cfg)))
      (is (= ["p1"] (:presets cfg)))
      (is (= 7 (:sliding-window-size cfg)))))
  (testing "opts-sourced keys"
    (let [cfg (spawn/build-spawn-config
                {:id "x"}
                {:task "do thing" :preset-content "P" :max-turns 10
                 :files ["f"] :token-budget 1000 :api-key "k"
                 :mcp-servers {:a 1} :agents {:b 2} :env-extra {:E "v"}}
                [])]
      (is (= "do thing" (:task cfg)))
      (is (= "P" (:preset-content cfg)))
      (is (= 10 (:max-turns cfg)))
      (is (= ["f"] (:files cfg)))
      (is (= 1000 (:token-budget cfg)))
      (is (= "k" (:api-key cfg)))
      (is (= {:a 1} (:mcp-servers cfg)))
      (is (= {:b 2} (:agents cfg)))
      (is (= {:E "v"} (:env cfg))))))

(deftest build-spawn-config-routes-role-tool-policy
  (let [cfg (spawn/build-spawn-config {:id "role-ling"}
                                        {:allowed-tools ["read_file" "carto"]
                                         :disallowed-tools ["bash"]} [])
        plain (spawn/build-spawn-config {:id "plain-ling"} {} [])]
    (is (= ["read_file" "carto"] (:allowed-tools cfg)))
    (is (= ["bash"] (:disallowed-tools cfg)))
    (is (not (contains? plain :allowed-tools)))
    (is (not (contains? plain :disallowed-tools)))))

(deftest build-spawn-config-context-budget-wins
  (testing "ling context carries the budget into the headless adapter"
    (is (= 900
           (:token-budget
            (spawn/build-spawn-config {:id "ctx-budget" :token-budget 900}
                                      {:token-budget 1400}
                                      [])))))
  (testing "legacy option-only callers still provide a budget"
    (is (= 1400
           (:token-budget
            (spawn/build-spawn-config {:id "opts-budget"}
                                      {:token-budget 1400}
                                      []))))))

;; --- project scope survives the projection (A2A-LING-INBOX cause 3) ---------
;;
;; The tool bridge builds its piggyback drain from [:agent-id :project-id]; a
;; drain with no project reads the GLOBAL cursor alone, so a project-scoped
;; directed shout reaches the ling's inbox and is then filtered away. ling-ctx
;; has always carried :project-id — this projection used to drop it.

(deftest build-spawn-config-carries-project-scope
  (testing "ctx :project-id reaches the loop config"
    (let [cfg (spawn/build-spawn-config
                {:id "ling-1" :cwd "/tmp" :project-id "hive-mcp"} {} [])]
      (is (= "hive-mcp" (:project-id cfg)))))
  (testing "a ctx without one stays global, and the key is stripped"
    (let [cfg (spawn/build-spawn-config {:id "ling-1"} {} [])]
      (is (not (contains? cfg :project-id)))))
  (testing "the drain identity the bridge derives is project-scoped, not bare"
    (let [cfg (spawn/build-spawn-config
                {:id "inbox-b" :project-id "hive-mcp"} {} [])]
      ;; what hive-agent.loop.bb-agentic/make-tool-executor puts on the
      ;; ToolContext, and hive-mcp.channel.piggyback-tap/drain-all! reads
      (is (= ["inbox-b" "hive-mcp"] [(:agent-id cfg) (:project-id cfg)])))))

(defspec build-spawn-config-no-nil-vals 100
  (prop/for-all [task     (gen/one-of [(gen/return nil) gen/string-alphanumeric])
                 cwd      (gen/one-of [(gen/return nil) gen/string-alphanumeric])
                 model    (gen/one-of [(gen/return nil) gen/string-alphanumeric])
                 turns    (gen/one-of [(gen/return nil) gen/nat])]
    (let [cfg (spawn/build-spawn-config
                {:id "x" :cwd cwd :model model}
                {:task task :max-turns turns}
                [])]
      (every? some? (vals cfg)))))

;; =============================================================================
;; classify-spawn-status
;; =============================================================================

(deftest classify-spawn-status-cases
  (is (= :error (spawn/classify-spawn-status {:error true})))
  (is (= :error (spawn/classify-spawn-status {:timeout true})))
  (is (= :error (spawn/classify-spawn-status {:error true :timeout true})))
  (is (= :idle  (spawn/classify-spawn-status {})))
  (is (= :idle  (spawn/classify-spawn-status {:result "ok"})))
  (is (= :idle  (spawn/classify-spawn-status {:turns 3 :tool-calls-made 0}))))

(deftest retryable-abort-is-limited-to-no-tool-side-effects
  (is (true? (spawn/retryable-abort? {:aborted? true :tool-calls-made 0})))
  (is (true? (spawn/retryable-abort? {:aborted? true})))
  (is (false? (spawn/retryable-abort? {:aborted? true :tool-calls-made 1})))
  (is (false? (spawn/retryable-abort? {:error true :tool-calls-made 0})))
  (is (false? (spawn/retryable-abort? nil))))

(defspec classify-spawn-status-domain 200
  (prop/for-all [err     (gen/one-of [(gen/return nil) gen/boolean])
                 timeout (gen/one-of [(gen/return nil) gen/boolean])]
    (contains? #{:error :idle}
               (spawn/classify-spawn-status
                 (cond-> {}
                   (some? err)     (assoc :error err)
                   (some? timeout) (assoc :timeout timeout))))))

;; =============================================================================
;; spawn-event-payload
;; =============================================================================

(deftest spawn-event-payload-completed
  (let [{:keys [event-type payload]}
        (spawn/spawn-event-payload "ling-1"
                                   {:turns 3 :tool-calls-made 7 :result "ok"})]
    (is (= :spawn/completed event-type))
    (is (= "ling-1" (:agent-id payload)))
    (is (= 3 (:turns payload)))
    (is (= 7 (:tool-calls payload)))
    (is (not (contains? payload :error-message)))))

(deftest spawn-event-payload-failed
  (testing "explicit :error-message used when present"
    (let [{:keys [event-type payload]}
          (spawn/spawn-event-payload "ling-1"
                                     {:error true :error-message "boom"
                                      :turns 1 :tool-calls-made 0})]
      (is (= :spawn/failed event-type))
      (is (= "boom" (:error-message payload)))
      (is (= 1 (:turns payload)))))
  (testing "fallback to :result when :error-message absent"
    (let [{:keys [payload]} (spawn/spawn-event-payload "x"
                                                       {:error true :result "fail msg"})]
      (is (= "fail msg" (:error-message payload)))))
  (testing "final fallback string when both absent"
    (let [{:keys [payload]} (spawn/spawn-event-payload "x" {:error true})]
      (is (= "Loop failed without details" (:error-message payload))))))

(deftest spawn-event-payload-default-counters
  (testing "missing :turns / :tool-calls-made default to 0"
    (let [{:keys [payload]} (spawn/spawn-event-payload "x" {:result "ok"})]
      (is (= 0 (:turns payload)))
      (is (= 0 (:tool-calls payload))))))

(deftest spawn-event-payload-timeout-is-a-failure
  (let [{:keys [event-type payload]}
        (spawn/spawn-event-payload "x" {:timeout true :turns 27 :tool-calls-made 40})]
    (is (= :spawn/failed event-type))
    (is (= :timeout (:termination payload)))
    (is (= 27 (:turns payload)))
    (is (= 40 (:tool-calls payload)))
    (is (= "Loop timed out after 27 turns" (:error-message payload)))))

(deftest with-live-counts-fills-only-timeouts
  (testing "a timeout takes its counts from the loop cost"
    (is (= {:timeout true :turns 14 :tool-calls-made 9}
           (spawn/with-live-counts {:timeout true} {:turns 14 :tool-calls 9}))))
  (testing "a cost without counts yields zeros, not nils"
    (is (= {:timeout true :turns 0 :tool-calls-made 0}
           (spawn/with-live-counts {:timeout true} {}))))
  (testing "a finished result keeps its own counts"
    (let [r {:turns 3 :tool-calls-made 2 :result "ok"}]
      (is (= r (spawn/with-live-counts r {:turns 99 :tool-calls 99}))))))

(defspec spawn-event-payload-event-type 200
  (prop/for-all [err     (gen/one-of [(gen/return nil) gen/boolean])
                 timeout (gen/one-of [(gen/return nil) gen/boolean])
                 turns   (gen/one-of [(gen/return nil) gen/nat])
                 tcs     (gen/one-of [(gen/return nil) gen/nat])]
    (let [result (cond-> {}
                   (some? err)     (assoc :error err)
                   (some? timeout) (assoc :timeout timeout)
                   (some? turns)   (assoc :turns turns)
                   (some? tcs)     (assoc :tool-calls-made tcs))
          {:keys [event-type payload]} (spawn/spawn-event-payload "x" result)]
      (and (contains? #{:spawn/completed :spawn/failed} event-type)
           (= "x" (:agent-id payload))
           (= (boolean (or err timeout)) (= :spawn/failed event-type))
           (or (not= :spawn/failed event-type)
               (string? (:error-message payload)))))))

;; =============================================================================
;; task-ids
;; =============================================================================

(deftest task-ids-name-the-task-a-ling-serves
  (testing "opts win over ctx"
    (is (= {:task-id "o" :kanban-task-id "ko"}
           (spawn/task-ids {:task-id "c" :kanban-task-id "kc"} {:task-id "o" :kanban-task-id "ko"}))))
  (testing "ctx fills what opts leave out"
    (is (= {:task-id "c"} (spawn/task-ids {:task-id "c"} {}))))
  (testing "a kanban task with no task id of its own is the task id"
    (is (= {:task-id "k" :kanban-task-id "k"} (spawn/task-ids nil {:kanban-task-id "k"}))))
  (testing "none known: nothing"
    (is (= {} (spawn/task-ids nil nil)))))

(deftest build-spawn-config-carries-the-task-ids
  (let [cfg (spawn/build-spawn-config {:id "ling-1"} {:task "t" :kanban-task-id "kb-1"} nil)]
    (is (= "kb-1" (:task-id cfg)))
    (is (= "kb-1" (:kanban-task-id cfg))))
  (let [cfg (spawn/build-spawn-config {:id "ling-1"} {:task "t"} nil)]
    (is (not (contains? cfg :task-id)) "nil ids are stripped")))
