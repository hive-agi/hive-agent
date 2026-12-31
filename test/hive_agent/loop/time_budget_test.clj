(ns hive-agent.loop.time-budget-test
  "A ling run's optional wall-clock budget (hive-agent.loop.time-budget),
   driven by a FAKE clock: no sleeps, no real time.

   Absent, a run is unchanged. Once its deadline has passed the kernel makes
   one tool-less wrap-up call, whose text is the result, and the run ends as
   :outcome/time-budget: shouted :truncated {:termination :time-budget},
   collectable, and never read as a clean completion."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.loop.schema :as lschema]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.swarm.wave-params :as wp]))

;; =============================================================================
;; Fixtures: a fake clock and a scripted model
;; =============================================================================

(defn- fake-clock
  "A clock port over an atom of epoch ms: [clock now*]."
  []
  (let [now* (atom 1000000)]
    [(fn [] @now*) now*]))

(def ^:private tool-call
  {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]})

(defn- ticking-llm
  "An llm-fn that advances NOW* by STEP-MS per call and keeps calling tools,
   except on a :budget/final? call, where it answers REPORT. Records every
   call-state it sees into CALLS."
  [now* step-ms calls report]
  (fn [_ctx state]
    (swap! calls conj state)
    (swap! now* + step-ms)
    (if (:budget/final? state)
      {:content report}
      tool-call)))

;; =============================================================================
;; L1: the pure calculations
;; =============================================================================

(deftest budget-ms-only-a-positive-integer-sets-a-limit
  (is (= 5000 (tb/budget-ms 5000)))
  (is (nil? (tb/budget-ms nil)))
  (is (nil? (tb/budget-ms 0)))
  (is (nil? (tb/budget-ms -1)))
  (is (nil? (tb/budget-ms "5000"))))

(deftest deadline-and-expiry
  (is (= 1500 (tb/deadline 1000 500)))
  (is (nil? (tb/deadline 1000 nil)) "no budget, no deadline")
  (is (false? (tb/expired? nil 999999999)) "no deadline never expires")
  (is (false? (tb/expired? 1500 1499)))
  (is (true? (tb/expired? 1500 1500)))
  (is (true? (tb/expired? 1500 2000))))

(deftest result-text-keeps-the-report-and-names-the-limit
  (is (= "did X\n\n[TIME_BUDGET] wall-clock budget of 500 ms exhausted"
         (tb/result-text "did X" 500)))
  (is (= "[TIME_BUDGET] wall-clock budget of 500 ms exhausted"
         (tb/result-text "" 500))))

(deftest time-held-by-a-wait-is-not-charged-to-the-lease
  (let [l (tb/lease 0 1000)]
    (testing "while it is held the time left stands still"
      (is (= 900 (tb/time-left (tb/hold l :queue 100) 5000)))
      (is (false? (tb/lapsed? (tb/hold l :queue 100) 5000))))
    (testing "and the wait is added to the deadline when it ends"
      (is (= 900 (tb/time-left (-> l (tb/hold :queue 100) (tb/release :queue 600)) 600))))
    (testing "overlapping waits count once: the union of their intervals"
      (let [l (-> l (tb/hold :queue 100) (tb/hold :rate-limit 200)
                  (tb/release :queue 300) (tb/release :rate-limit 400))]
        (is (= 300 (:time/uncharged-ms l)))
        (is (= 1300 (:time/deadline l)))))
    (testing "a hold is taken once and an unheld release changes nothing"
      (is (= 900 (tb/time-left (-> l (tb/hold :queue 100) (tb/hold :queue 500)) 600)))
      (is (= l (tb/release l :queue 700)))
      (is (nil? (tb/hold nil :queue 1))))))

(deftest the-ceiling-bounds-grants-and-waits
  (let [grace tb/hard-grace-ms
        l     (tb/lease 0 1000 (+ 5000 grace))]
    (is (= 4000 (tb/grantable-ms l 60000 0)) "a grant is cut at the ceiling")
    (is (= 5000 (:time/deadline (tb/extend-lease l 60000 0))))
    (is (= 5000 (:time/granted-ms (tb/extend-lease l 60000 0))) "and counts what it really gave")
    (is (true? (tb/lapsed? (tb/hold l :queue 100) 5000)) "no wait outlasts it")
    (testing "a budget longer than the ceiling keeps its length"
      (is (= 9000 (:time/deadline (tb/lease 0 9000 10)))))
    (testing "without a ceiling a grant is not cut"
      (is (= 60000 (tb/grantable-ms (tb/lease 0 1000) 60000 0))))))

(deftest a-grant-after-the-deadline-counts-from-when-it-lands
  (let [grace tb/hard-grace-ms
        l     (tb/lease 0 1000 (+ 5000 grace))]
    (is (= 1500 (:time/deadline (tb/extend-lease l 500 400))) "in time: added to the deadline")
    (is (= 3500 (:time/deadline (tb/extend-lease l 500 3000))) "late: added to now")
    (is (= 1500 (:time/granted-ms (tb/extend-lease l 500 3000))) "and counted once")
    (is (= 5000 (:time/deadline (tb/extend-lease l 9000 3000))) "never past the ceiling")
    (testing "a held clock has not run out, so nothing is late"
      (is (= 500 (- (tb/time-left (tb/extend-lease (tb/hold l :queue 100) 500 3000) 3000)
                    (tb/time-left (tb/hold l :queue 100) 3000)))))
    (testing "the last call closes the lease"
      (is (= 0 (tb/grantable-ms (tb/wrap-up l 1000) 60000 1000)))
      (is (= (tb/wrap-up l 1000) (tb/extend-lease (tb/wrap-up l 1000) 60000 1000))))))

(deftest a-run-is-stopped-from-outside-only-past-lease-plea-and-grace
  (let [grace tb/hard-grace-ms
        l     (tb/lease 0 1000 (+ 5000 grace))]
    (is (= (+ 1000 grace) (tb/hard-stop-at l nil 0)))
    (is (= (+ 3000 grace) (tb/hard-stop-at l 3000 0)) "an open plea holds it back")
    (is (= (+ 5000 grace) (tb/hard-stop-at l 99999999 0)) "but never past the ceiling")
    (is (= (+ 5000 grace) (tb/hard-stop-at (tb/hold l :queue 0) nil 99999999)))
    (is (nil? (tb/hard-stop-at nil nil 0)))))

(deftest the-model-is-warned-once-at-each-level
  (let [l    (tb/lease 0 1000)
        said (fn [l now] (tb/warning-notice l now true))]
    (is (nil? (tb/warn-level l 799)))
    (is (= 80 (tb/warn-level l 800)))
    (is (nil? (tb/warn-level (tb/note-warned l 80) 900)))
    (is (= 95 (tb/warn-level (tb/note-warned l 80) 950)))
    (testing "a long turn past both levels is told the higher one only"
      (is (= 95 (tb/warn-level l 990)))
      (is (nil? (tb/warn-level (tb/note-warned l 95) 995))))
    (is (nil? (tb/warn-level l 1000)) "a lapsed lease gets the wrap-up, not a warning")
    (testing "a grant arms both again"
      (is (= 80 (tb/warn-level (-> l (tb/note-warned 95) (tb/extend-lease 1000 960)) 1700))))
    (is (re-find #"Commit, push and save your report now" (said l 800)))
    (is (re-find #"request_turns" (said l 800)))))

;; =============================================================================
;; The kernel
;; =============================================================================

(deftest no-time-budget-leaves-the-run-unchanged
  (let [[clock now*] (fake-clock)
        calls (atom [])
        ;; 10 tool turns, each "taking" an hour, then a text answer.
        n     (atom 0)
        llm   (fn [_ _]
                (swap! calls conj :call)
                (swap! now* + 3600000)
                (if (< (swap! n inc) 10) tool-call {:content "done"}))
        out   (bb-ling/run-bb-ling {:task "t" :llm-fn llm :max-turns 50 :clock clock})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= "done" (:result out)))
    (is (= 10 (count @calls)))))

(deftest expiry-buys-one-tool-less-wrap-up-turn-then-ends-the-run
  (let [[clock now*] (fake-clock)
        calls  (atom [])
        llm    (ticking-llm now* 400 calls "REPORT: half done")
        out    (bb-ling/run-bb-ling {:task "t" :llm-fn llm :max-turns 50
                                     :time-budget-ms 1000 :clock clock})
        finals (filter :budget/final? @calls)]
    (testing "the run ends by its wall-clock budget"
      (is (= :outcome/time-budget (:adt/variant out))))
    (testing "turns 1-3 ran (0, 400, 800 ms < 1000); the 4th call is the wrap-up"
      (is (= 4 (count @calls)))
      (is (= 1 (count finals)) "exactly one wrap-up call")
      (is (:budget/final? (last @calls)) "the wrap-up is the last call"))
    (testing "the wrap-up call carries the time-budget notice"
      (is (some #(= tb/wrap-up-notice (:content %))
                (:budget/notices (last @calls)))))
    (testing "the wrap-up's text is the result, marked"
      (is (re-find #"^REPORT: half done" (:result out)))
      (is (re-find #"\[TIME_BUDGET\]" (:result out))))
    (is (= 4 (:turns out)))
    (is (= 3 (:tool-calls-made out)))))

(deftest a-budget-already-spent-wraps-up-on-the-first-call
  (let [[clock now*] (fake-clock)
        calls (atom [])
        ;; The clock jumps past the deadline before the first turn boundary.
        clock' (let [first? (atom true)]
                 (fn [] (if (compare-and-set! first? true false)
                          (clock)
                          (+ (clock) 10000))))
        out   (bb-ling/run-bb-ling {:task "t" :llm-fn (ticking-llm now* 1 calls "nothing done")
                                    :max-turns 50 :time-budget-ms 5000 :clock clock'})]
    (is (= :outcome/time-budget (:adt/variant out)))
    (is (= 1 (count @calls)))
    (is (:budget/final? (first @calls)))))

(deftest a-run-that-finishes-in-time-completes
  (let [[clock now*] (fake-clock)
        n   (atom 0)
        llm (fn [_ _] (swap! now* + 100) (if (< (swap! n inc) 3) tool-call {:content "ok"}))
        out (bb-ling/run-bb-ling {:task "t" :llm-fn llm :max-turns 50
                                  :time-budget-ms 10000 :clock clock})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= "ok" (:result out)))))

(deftest a-run-hears-each-warning-once-before-its-wrap-up
  (let [[clock now*] (fake-clock)
        calls (atom [])
        out   (bb-ling/run-bb-ling {:task "t" :llm-fn (ticking-llm now* 100 calls "r") :max-turns 150
                                    :time-budget-ms 10000 :clock clock})
        clock-notice #(when (.startsWith ^String (:content %) "Wall clock: ") (:content %))
        told  (keep-indexed (fn [n call] (when-let [t (some clock-notice (:budget/notices call))] [n t]))
                            @calls)]
    (is (= :outcome/time-budget (:adt/variant out)))
    (is (= [80 95] (map first told)) "at 8 s and at 9.5 s of 10, never again")
    (is (every? #(.contains ^String (second %) "Commit, push and save your report now") told))))

(deftest a-run-on-its-last-call-hears-no-low-time-warning
  ;; out of turns at 85% of its clock: the last call has no tools to commit with
  (let [[clock now*] (fake-clock)
        calls (atom [])]
    (bb-ling/run-bb-ling {:task "t" :llm-fn (ticking-llm now* 425 calls "r") :clock clock :time-budget-ms 1000
                          :budget (atom (budget/initial {:max-turns 2 :judge :policy :wrap-up? true}))})
    (is (= [nil nil true] (map :budget/final? @calls)))
    (is (not-any? #(.startsWith ^String (:content %) "Wall clock: ") (:budget/notices (last @calls))))))

(deftest the-clock-wins-over-an-exhausted-turn-budget
  (testing "out of both turns and time at one boundary: the clock is reported,
            since no judge can extend it"
    (let [[clock now*] (fake-clock)
          calls (atom [])
          out   (bb-ling/run-bb-ling {:task "t" :llm-fn (ticking-llm now* 500 calls "r")
                                      :max-turns 2 :time-budget-ms 1000 :clock clock})]
      (is (= :outcome/time-budget (:adt/variant out)))
      (is (= 1 (count (filter :budget/final? @calls)))))))

;; =============================================================================
;; The result contract
;; =============================================================================

(deftest a-time-budget-result-is-never-a-clean-completion
  (let [rm (outcomes/outcome->result-map
            (outcomes/loop-outcome :outcome/time-budget
                                   {:result "r" :turns 3 :tool-calls-made 2 :kg-path ""}))]
    (is (true? (:time-budget? rm)))
    (is (not (lschema/clean-completion? rm)))
    (is (= :time-budget (xs/result->termination rm)))
    (is (= :truncated (xs/exit-event {:termination :time-budget})))
    (is (not (xs/failure? {:termination :time-budget})))
    (is (= :clean (spawn/end-class {:termination :time-budget}))
        "a limit is a clean end: a dispatch does not recycle it")))

(deftest spawn-event-payload-names-the-termination
  (let [result {:result "r" :turns 3 :tool-calls-made 2 :time-budget? true}
        {:keys [event-type payload]} (spawn/spawn-event-payload "ling" result {:task-id "t1"})]
    (is (= :spawn/completed event-type) "truncated runs ride the completed path")
    (is (= :time-budget (:termination payload)))
    (is (= "t1" (:task-id payload)))))

;; =============================================================================
;; The spawn surface
;; =============================================================================

(deftest build-spawn-config-carries-the-time-budget
  (is (= 60000 (:time-budget-ms (spawn/build-spawn-config {} {:task "t" :time-budget-ms 60000} nil))))
  (is (= 5000 (:time-budget-ms (spawn/build-spawn-config {:time-budget-ms 5000}
                                                         {:task "t" :time-budget-ms 60000} nil)))
      "the member ctx wins over the dispatch opts")
  (is (not (contains? (spawn/build-spawn-config {} {:task "t"} nil) :time-budget-ms))
      "absent stays absent: no limit"))

(deftest kernel-opts-pass-the-time-budget-and-clock
  (let [clock (fn [] 0)]
    (is (= {:time-budget-ms 10 :clock clock}
           (select-keys (bba/kernel-opts {:time-budget-ms 10 :clock clock :other 1})
                        [:time-budget-ms :clock])))))

(deftest wave-members-take-time-budget-ms
  (testing "member-level"
    (is (= 30000 (:time-budget-ms (wp/normalize-provider {"model" "k3" "time_budget_ms" 30000})))))
  (testing "wave-level is the default; a member's own wins"
    (let [spec (wp/wave-spec-from-params
                {:task "t" :time_budget_ms 9000
                 :providers [{"model" "k3"} {"model" "k3" "time_budget_ms" 1000}]})]
      (is (= [9000 1000] (mapv :time-budget-ms (:providers spec))))))
  (testing "absent: no key"
    (is (not (contains? (wp/normalize-provider {"model" "k3"}) :time-budget-ms)))))

;; =============================================================================
;; End to end through the loop: shouted and collectable
;; =============================================================================

(deftest an-expired-run-is-shouted-truncated-and-collectable
  (let [[clock now*] (fake-clock)
        shouts (atom [])
        calls  (atom [])
        loop   (bba/make-bb-agentic-loop
                {:agent-id       "ling-tb"
                 :task           "long task"
                 :project-id     "proj"
                 :parent-id      "coord-1"
                 :task-id        "task-tb"
                 :chat-points?   false
                 :stall-ms       0
                 :max-turns      50
                 :time-budget-ms 1000
                 :clock          clock
                 :llm-fn         (ticking-llm now* 300 calls "REPORT: stopped at step 4")
                 :shout-fn       (fn [a e d] (swap! shouts conj [a e d]) nil)})
        _      (agentic/start! loop {})
        result (agentic/collect-response! loop {:timeout-ms 5000})
        terms  (filterv (comp xs/terminal-events second) @shouts)
        [[_ ev data]] terms]
    (testing "collectable: the result is delivered with its termination"
      (is (not (:timeout result)))
      (is (= :outcome/time-budget (:outcome-variant result)))
      (is (true? (:time-budget? result)))
      (is (re-find #"REPORT: stopped at step 4" (:result result))))
    (testing "shouted once, :truncated {:termination :time-budget}, routed"
      (is (= 1 (count terms)))
      (is (= :truncated ev))
      (is (= :time-budget (:termination data)))
      (is (= "coord-1" (:parent-id data)))
      (is (= "task-tb" (:task-id data))))
    (testing "the session ends done, not errored"
      (is (= :session/done (:adt/variant (agentic/session-state loop)))))))
