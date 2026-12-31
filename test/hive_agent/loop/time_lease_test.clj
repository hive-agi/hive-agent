;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.time-lease-test
  "Every ling runs on a time lease, whether its spawn named one or not: the
   default comes from config, waits are not charged to it, and the collector's
   hard limit follows it. Clocks are fakes; no run here waits for real time."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.config :as config]
            [hive-agent.llm.rate-limit-wait :as rate-limit-wait]
            [hive-agent.llm.request-fsm :as request-fsm]
            [hive-agent.llm.resilience :as resilience]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.hard-limit :as hard-limit]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.heavy-wait :as heavy-wait]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.loop.wait-clock :as wait-clock]
            [hive-agent.swarm.run-facts :as run-facts]
            [hive-contracts.agent.ports :as agentic]
            [hive-dsl.result :as r]
            [hive-spi.addon.headless :as headless]))

(def ^:private hour 3600000)

(def ^:private tool-call
  {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]})

(defn- until
  "Poll F for up to 5 s; its first truthy value."
  [f]
  (let [end (+ (System/currentTimeMillis) 5000)]
    (loop []
      (or (f) (when (< (System/currentTimeMillis) end) (Thread/sleep 5) (recur))))))

;; =============================================================================
;; The hard limit follows the lease
;; =============================================================================

(defn- leased-loop
  "A loop whose run never answers; LEFT* holds its ms to the hard stop. Each
   collect calls ON-COLLECT with its timeout."
  [left* on-collect]
  (reify agentic/IAgenticLoop
    (collect-response! [_ {:keys [timeout-ms]}] (on-collect timeout-ms))
    (cost [_] {:turns 7 :tool-calls 3 :ms-to-hard-stop @left*})))

(deftest the-collector-gives-up-only-past-the-hard-stop
  (testing "a limit that moves on while it waits is followed"
    (let [left*  (atom 1000)
          waits* (atom [])
          moves* (atom [90000 500 0])
          run    (leased-loop left* (fn [ms]
                                      (swap! waits* conj ms)
                                      (reset! left* (first @moves*))
                                      (swap! moves* rest)
                                      {:timeout true}))]
      (is (= {:timeout true} (hard-limit/collect! run {:lease-ms 1 :ceiling-ms 1})))
      (is (= [1000 60000 500] @waits*) "asked again at least every minute")))
  (testing "a run that answers is collected"
    (is (= {:result "ok"}
           (hard-limit/collect! (leased-loop (atom 10) (constantly {:result "ok"})) {:ceiling-ms 1}))))
  (testing "a run without a clock is bounded by the ceiling"
    (let [now*   (atom 0)
          waits* (atom 0)
          run    (leased-loop (atom nil) (fn [ms] (swap! waits* inc) (swap! now* + ms) {:timeout true}))]
      (is (= {:timeout true}
             (hard-limit/collect! run {:ceiling-ms 150000 :now-ms (fn [] @now*)})))
      (is (= 150000 @now*))
      (is (= 3 @waits*))))
  (testing "a loop that holds no lease keeps the plain collect timeout"
    (let [asked* (atom [])
          plain  (reify agentic/IAgenticLoop
                   (collect-response! [_ {:keys [timeout-ms]}] (swap! asked* conj timeout-ms) {:timeout true}))]
      (is (= {:timeout true} (hard-limit/collect! plain {:lease-ms 77 :ceiling-ms 1})))
      (is (= [77] @asked*)))))

(deftest a-reload-of-the-collectors-code-keeps-the-bound-of-a-live-run
  (let [now* (atom 0)
        run  (bba/make-bb-agentic-loop
              {:agent-id (str "tl-reload-" (random-uuid)) :task "t" :chat-points? false :stall-ms 0
               :clock (fn [] @now*) :time-budget-ms 1000 :shout-fn (constantly nil) :tree-fn (constantly nil)
               :llm-fn (let [gate (promise)] (fn [_ _] (deref gate 10000 nil) {:content "late"}))})]
    (agentic/start! run {})
    (is (until #(:ms-to-hard-stop (agentic/cost run))))
    (reset! now* (+ 1000 tb/hard-grace-ms))
    ;; the protocol fns, vars and records of the namespace are all made anew
    (require 'hive-agent.loop.hard-limit :reload)
    (let [collected (future ((resolve 'hive-agent.loop.hard-limit/collect!)
                             run {:lease-ms 60000 :ceiling-ms (* 24 hour) :poll-ms 10}))]
      (is (= {:timeout true} (deref collected 3000 ::for-ever)))
      (future-cancel collected))
    (agentic/abort! run)))

(deftest an-open-plea-holds-the-hard-stop-back
  (let [b     (assoc (budget/initial {:max-turns 5}) :time (tb/lease 0 1000) :clock-fn (constantly 1000))
        wall  5000000
        plead (fn [b] (plea/open b (plea/plea "p" {:minutes 5 :reason "r"} wall 60000)))]
    (is (= tb/hard-grace-ms (hard-limit/budget-ms-to-hard-stop b wall)))
    (is (= (+ 60000 tb/hard-grace-ms) (hard-limit/budget-ms-to-hard-stop (plead b) wall)))
    (is (nil? (hard-limit/budget-ms-to-hard-stop (dissoc b :time) wall)))))

;; =============================================================================
;; Through the adapter
;; =============================================================================

(defn- spawn!
  "Spawn a ling through the adapter on a fake clock. LLM is (fn [now* state]).
   Returns {:config :now* :shouts* :loop}; every shout lands in :shouts*."
  [id opts llm]
  (let [now*    (atom 1000000)
        shouts* (atom [])
        seen*   (promise)
        backend (adapter/make-agentic-loop-backend
                 (fn [ling-id cfg]
                   (let [run (bba/make-bb-agentic-loop
                              (assoc cfg :agent-id ling-id :chat-points? false :stall-ms 0
                                     :clock (fn [] @now*) :max-turns 1000
                                     :heavy-wait-fn (constantly nil)
                                     :shout-fn (fn [_ e d] (swap! shouts* conj [e d]) nil)
                                     :llm-fn (fn [_ state] (llm now* state))))]
                     (deliver seen* {:config cfg :loop run})
                     run))
                 :test #{})]
    (headless/headless-spawn! backend {:id id :cwd "/tmp"}
                              (merge {:task "t" :first-turn-grace-ms 0} opts))
    (merge @seen* {:now* now* :shouts* shouts*})))

(deftest a-spawn-that-names-no-time-gets-the-configured-lease
  (let [calls* (atom 0)
        {:keys [config loop shouts*]}
        (spawn! (str "tl-default-" (random-uuid)) {}
                (fn [now* state]
                  (swap! calls* inc)
                  (swap! now* + 60000)
                  (if (:budget/final? state) {:content "REPORT"} tool-call)))
        lease-ms (config/resolve-headless-spawn-timeout-ms)
        result   (agentic/collect-response! loop {:timeout-ms 5000})]
    (is (= lease-ms (:time-budget-ms config)))
    (is (= (config/resolve-ling-time-ceiling-ms) (:time-ceiling-ms config)))
    (is (= :outcome/time-budget (:outcome-variant result)) "it wrapped up, it was not cut")
    (is (= (inc (quot lease-ms 60000)) @calls*))
    (is (= [:truncated] (keep (fn [[e _]] (when (xs/terminal-events e) e)) @shouts*)))))

(deftest a-spawns-own-time-wins-over-the-configured-lease
  (let [answer (fn [_ _] {:content "done"})
        lease  (fn [opts] (:time-budget-ms (:config (spawn! (str "tl-own-" (random-uuid)) opts answer))))]
    (is (= 5000 (lease {:time-budget-ms 5000})))
    (is (= (config/resolve-headless-spawn-timeout-ms) (lease {}) (lease {:time-budget-ms 0}))
        "0 names no time, like an absent one")))

(deftest without-a-config-key-a-ling-has-three-hours
  (is (= (* 3 hour) (config/resolve-headless-spawn-timeout-ms)))
  (testing "a ling that is spawned without a task and dispatched later has the same"
    (is (= (* 3 hour) (:time-budget-ms (#'adapter/spawn-config {:id "a"} {}))
           (:time-budget-ms (#'adapter/spawn-config {:id "a"} {:task "t"}))))))

(deftest a-run-held-in-one-call-is-cut-at-its-hard-stop-and-not-before
  (let [gate   (promise)
        {:keys [loop now*]} (spawn! (str "tl-hung-" (random-uuid)) {:time-budget-ms (* 3 hour)}
                                    (fn [_ _] (deref gate 10000 nil) {:content "late"}))
        limits {:lease-ms 1 :ceiling-ms (* 24 hour) :poll-ms 10}
        start  @now*
        left   #(:ms-to-hard-stop (agentic/cost loop))]
    (try
      (is (until left))
      (is (= (+ (* 3 hour) tb/hard-grace-ms) (left)))
      (reset! now* (+ start (* 3 hour) 1000))
      (is (pos? (left)) "past its lease it still has the grace to wrap up")
      (let [collected (future (hard-limit/collect! loop limits))]
        (is (= ::waiting (deref collected 100 ::waiting)))
        (reset! now* (+ start (* 3 hour) tb/hard-grace-ms))
        (is (= {:timeout true} (deref collected 5000 ::waiting))))
      (finally (deliver gate :go)))))

(deftest a-dispatched-run-is-always-collected-in-the-end
  (doseq [[why cost*] {"past its hard stop"        (atom {:turns 7 :tool-calls 3 :ms-to-hard-stop 50})
                       "past the ceiling, no lease" (atom {:turns 7 :tool-calls 3})}]
    (testing why
      (let [causes* (atom [])
            run     (reify
                      agentic/IAgenticLoop
                      (collect-response! [_ {:keys [timeout-ms]}]
                        (Thread/sleep (long (min 5 timeout-ms)))
                        (swap! cost* (fn [c] (cond-> c (:ms-to-hard-stop c) (update :ms-to-hard-stop - 25))))
                        {:timeout true})
                      (cost [_] @cost*)
                      xs/ICausedAbort
                      (abort-with! [_ cause] (swap! causes* conj (:termination cause)) {:aborted? true}))
            collect (future (#'adapter/collect-turn-result "tl-dispatch" {:timeout true} run {}))
            result  (deref collect 3000 ::still-collecting)]
        (future-cancel collect)
        (is (= {:timeout true :turns 7} (select-keys result [:timeout :turns])))
        (is (= [:timeout] @causes*) "the loop is ended, not left running")))))

(deftest a-live-run-goes-past-three-hours-on-its-supervisors-grant
  (let [budget* (atom (budget/initial {:max-turns 100}))
        now*    (atom 0)
        calls*  (atom 0)
        run     (bba/make-bb-agentic-loop
                 {:agent-id (str "tl-live-" (random-uuid)) :task "t" :chat-points? false :stall-ms 0
                  :clock (fn [] @now*) :budget budget* :shout-fn (constantly nil)
                  :time-budget-ms (* 3 hour) :time-ceiling-ms (* 24 hour)
                  :llm-fn (fn [_ _]
                            (swap! now* + (quot hour 2))
                            (when (= 5 (swap! calls* inc))
                              (budget/request! budget* {:source :external :turns 0 :minutes 120 :reason "live"}))
                            (if (< @calls* 9) tool-call {:content "done"}))})]
    (agentic/start! run {})
    (is (= :outcome/completed (:outcome-variant (agentic/collect-response! run {:timeout-ms 5000}))))
    (is (= (* 9 (quot hour 2)) @now*) "four and a half hours")))

;; =============================================================================
;; Waits are not charged
;; =============================================================================

(defn- timed-budget [ms now*]
  (atom (assoc (budget/initial {:max-turns 10}) :time (tb/lease 0 ms) :clock-fn (fn [] @now*))))

(deftest time-in-the-heavy-queue-is-not-charged
  (let [id     (str "tl-q-" (random-uuid))
        now*   (atom 100)
        b*     (timed-budget 1000 now*)
        state* (atom {:phase {:phase :tools}})
        sample (wait-clock/queue-watch {:agent-id id :budget* b* :state* state* :scope {:run-id "r1"}})
        left   #(tb/time-left (:time @b*) @now*)
        spend! (fn [ms] (sample) (let [before (left)] (swap! now* + ms) (sample) (- before (left))))
        mark!  (fn [run state run-id] (heavy-wait/mark! id run state {:run-id run-id}))]
    (try
      (mark! :a :queued "r1")
      (is (= 0 (spend! 5000)) "queued")
      (testing "one run in a slot and another still queued: still waiting for a slot"
        (mark! :a :running "r1")
        (mark! :b :queued "r1")
        (is (= 0 (spend! 1000))))
      (testing "a run in a slot is work, and is charged"
        (heavy-wait/clear! id :b)
        (is (= 100 (spend! 100))))
      (testing "a ling that works on while a run of it is queued is charged"
        (mark! :a :queued "r1")
        (reset! state* {:phase {:phase :llm}})
        (is (= 100 (spend! 100)))
        (reset! state* {:phase {:phase :tools}}))
      (testing "what an earlier run of the same name left queued stops no clock"
        (mark! :a :queued "r0")
        (is (= 100 (spend! 100))))
      (testing "a probe that throws leaves the clock alone"
        ((wait-clock/queue-watch {:agent-id id :budget* b* :state* nil :scope {:run-id "r1"}}))
        (is (= 600 (left))))
      (finally (heavy-wait/clear! id)))))

(defn- hour-in-the-queue
  "Run a ling with a one second lease whose first tool batch waits an hour,
   while QUEUE! (fn [agent-id run-id] -> undo) says it is queued. -> its outcome,
   the minutes a supervisor read as uncharged meanwhile, and the lease."
  [queue!]
  (let [id    (str "tl-queue-" (random-uuid))
        now*  (atom 0)
        n*    (atom 0)
        seen* (atom nil)
        run   (bba/make-bb-agentic-loop
               {:agent-id id :task "t" :chat-points? false :stall-ms 0 :tree-fn (constantly nil)
                :clock (fn [] @now*) :time-budget-ms 1000 :queue-poll-ms 5 :max-turns 10
                :shout-fn (constantly nil)
                :llm-fn (fn [_ state]
                          (cond
                            (:budget/final? state) {:content "CUT SHORT"}
                            (= 1 (swap! n* inc))
                            (do (bb-provider/*phase-fn* {:phase :tools :turn 1 :tools ["swarm"]})
                                (let [undo! (queue! id (run-facts/run-for-agent id))
                                      row   #(ledger/lease-row id (ledger/lookup id) @now*)]
                                  (Thread/sleep 60)
                                  (reset! now* hour)
                                  (reset! seen* (:minutes-uncharged (row)))
                                  (undo!)
                                  (Thread/sleep 60))
                                tool-call)
                            :else {:content "done"}))})]
    (agentic/start! run {})
    (let [result (agentic/collect-response! run {:timeout-ms 5000})]
      {:outcome (:outcome-variant result) :seen @seen*
       :uncharged (get-in result [:budget :time :time/uncharged-ms])})))

(deftest only-the-fences-own-word-stops-the-clock
  (testing "an hour in the queue of `ss heavy` is free, and a supervisor sees it"
    (is (= {:outcome :outcome/completed :seen 60.0 :uncharged hour}
           (hour-in-the-queue (fn [id run-id]
                                (heavy-wait/mark! id :k :queued {:run-id run-id})
                                #(heavy-wait/clear! id :k))))))
  (testing "a marker file, which the ling could write itself, buys nothing"
    (is (= {:outcome :outcome/time-budget :seen nil :uncharged 0}
           (hour-in-the-queue (fn [id _]
                                (let [f (io/file heavy-wait/default-queue-dir (str id ".1"))]
                                  (io/make-parents f)
                                  (spit f "queued")
                                  #(io/delete-file f true))))))))

(deftest a-lease-counts-in-time-the-host-really-ran
  (let [run (bba/make-bb-agentic-loop
             {:agent-id (str "tl-suspend-" (random-uuid)) :task "t" :chat-points? false :stall-ms 0
              :time-budget-ms hour :max-turns 5 :shout-fn (constantly nil)
              :heavy-wait-fn (constantly nil) :tree-fn (constantly nil)
              :llm-fn (let [n* (atom 0)] (fn [_ _] (if (= 1 (swap! n* inc)) tool-call {:content "done"})))})
        wall (atom 0)]
    ;; the wall clock jumps four hours at every reading, as after a suspend
    (with-redefs [tb/system-clock #(swap! wall + (* 4 hour))]
      (agentic/start! run {})
      (is (= :outcome/completed (:outcome-variant (agentic/collect-response! run {:timeout-ms 5000})))))))

(deftest a-rate-limit-sleep-is-not-charged-and-other-sleeps-are
  (let [now*  (atom 0)
        b*    (timed-budget 100000 now*)
        nap   (fn [ms] (swap! now* + ms))
        spent #(- 100000 (tb/time-left (:time @b*) @now*))]
    (binding [rate-limit-wait/*around* (wait-clock/around-rate-limit b*)]
      (request-fsm/wait-handler {} {:wait-ms 30000 :attempt 0 :response {:status 429} :sleep-fn nap})
      (is (= [30000 0] [@now* (spent)]))
      (request-fsm/wait-handler {} {:wait-ms 4000 :attempt 0 :response {:status 503} :sleep-fn nap})
      (is (= 4000 (spent)) "a server error is charged")
      (testing "the recovery railway sleeps through the same port"
        (let [n* (atom 0)
              at @now*]
          (resilience/run-railway nil {}
                                  {:credential-source nil :max-retries 2 :sleep-fn nap
                                   :attempt-fn (fn [_ _]
                                                 (if (= 1 (swap! n* inc))
                                                   (r/err :llm/call-failed {:status 429 :recovery/class :rate-limited})
                                                   (r/ok {:content "ok"})))})
          (is (< at @now*))
          (is (= 4000 (spent))))))))

(deftest the-loop-binds-the-rate-limit-port-around-its-model-call
  (let [now* (atom 0)
        run  (bba/make-bb-agentic-loop
              {:agent-id (str "tl-429-" (random-uuid)) :task "t" :chat-points? false :stall-ms 0
               :clock (fn [] @now*) :time-budget-ms 1000 :max-turns 10 :shout-fn (constantly nil)
               :heavy-wait-fn (constantly nil)
               :llm-fn (fn [_ _]
                         (rate-limit-wait/sleep! true #(swap! now* + 7000))
                         {:content "done"})})]
    (agentic/start! run {})
    (let [result (agentic/collect-response! run {:timeout-ms 5000})]
      (is (= :outcome/completed (:outcome-variant result)))
      (is (= 7000 (get-in result [:budget :time :time/uncharged-ms]))))))
