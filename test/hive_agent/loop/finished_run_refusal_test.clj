(ns hive-agent.loop.finished-run-refusal-test
  "A message (ss reply -> hivemind nudge -> agent dispatch) to a ling whose
   run ended cleanly or by a deliberate kill is refused: it never starts a
   new run under the ling's name in the ling's worktree. The refusal names
   the finished run, the parent coordinator and the `agent spawn resume`
   path, and the ling's row keeps its real status. A run that ended
   involuntarily (a crash, a timeout, empty replies, a session-registry
   eviction) is still recycled by a dispatch. Only the spawning parent may
   run the name again. Stub loops, a stub reply port and an event observer
   (the events port) only."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-contracts.agent.ports :as agentic]
            [hive-contracts.agent.session-state :as ss]
            [hive-spi.addon.headless :as headless]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.swarm.response :as response]
            [hive-agent.loop.result-snapshot :as snapshot]))

(def ^:private seen
  "Every event emitted during a test, in order: [event-id payload]."
  (atom []))

(use-fixtures :each (fn [t]
                      (run-guard/reset-all!) (finished/reset-all!)
                      (reset! seen [])
                      (dispatch/observe! ::sink (fn [[id payload]] (swap! seen conj [id payload])))
                      (try (t)
                           (finally
                             (dispatch/unobserve! ::sink)
                             (run-guard/reset-all!) (finished/reset-all!)))))

(defn- events-of
  "The payloads of EVENT-ID emitted for AGENT-ID, in order."
  [event-id agent-id]
  (into [] (keep (fn [[id p]] (when (and (= id event-id) (= agent-id (:agent-id p))) p))) @seen))

(defn- statuses [agent-id]
  (mapv :status (events-of :headless/status-changed agent-id)))

(defn- stub-loop
  "A loop that finishes its run with RESULT the moment it starts."
  [result]
  (let [state (atom (ss/agent-session-state :session/idle))]
    (reify agentic/IAgenticLoop
      (session-state [_] @state)
      (start! [_ _] (reset! state (ss/agent-session-state :session/done)) {:session-id "stub"})
      (send-message! [_ _] {:queued? false :reason :not-running})
      (collect-response! [_ _] result)
      (abort! [_] {:aborted? true})
      (cost [_] {:total-cost-usd 0.0 :turns 1})
      (transcript [_] []))))

(defn- wait-until [pred]
  (loop [n 0]
    (cond (pred) true
          (> n 300) false
          :else (do (Thread/sleep 10) (recur (inc n))))))

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e {:message (ex-message e) :data (ex-data e)})))

(defn- spawned-and-ended
  "A backend whose first loop ends its spawned run with FIRST, every later
   loop with {:result \"again\"}; MADE counts the loops built. The ling LING-ID
   is spawned with a task and its run has ended (its record is written)."
  [ling-id first made]
  (let [backend (adapter/make-agentic-loop-backend
                 (fn [_ _] (stub-loop (if (= 1 (swap! made inc)) first {:result "again"})))
                 :test #{})]
    (headless/headless-spawn! backend {:id ling-id :cwd "/wt"} {:task "t" :first-turn-grace-ms 0})
    (is (wait-until #(finished/lookup ling-id)) "the spawned run ended")
    backend))

(defn- errored-loop
  "A loop whose run ended involuntarily (:session/errored)."
  []
  (reify agentic/IAgenticLoop
    (session-state [_] (ss/agent-session-state :session/errored))
    (start! [_ _] {:session-id "e"})
    (send-message! [_ _] {:sent? false :reason :not-running})
    (collect-response! [_ _] {:error true})
    (abort! [_] {:aborted? true})
    (cost [_] {:total-cost-usd 0.0 :turns 0})
    (transcript [_] [])))

(deftest a-recycle-whose-start-fails-for-another-reason-records-an-error
  (let [id      "fx-start-fails"
        made    (atom 0)
        backend (adapter/make-agentic-loop-backend
                 (fn [_ _]
                   (if (= 1 (swap! made inc))
                     (errored-loop)
                     (reify agentic/IAgenticLoop
                       (session-state [_] (ss/agent-session-state :session/idle))
                       (start! [_ _] (throw (ex-info "no credentials for provider"
                                                     {:error/type :auth/missing})))
                       (send-message! [_ _] {:sent? false :reason :not-running})
                       (collect-response! [_ _] {:timeout true})
                       (abort! [_] {:aborted? true})
                       (cost [_] {:total-cost-usd 0.0 :turns 0})
                       (transcript [_] []))))
                 :test #{})
        ctx     {:id id :cwd "/wt" :parent-id "coordinator:R"}]
    (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0})
    (headless/headless-dispatch! backend ctx {:task "a" :task-id "t-a"})
    (is (wait-until #(seq (events-of :headless/dispatch-failed id))))
    (is (wait-until #(= [:error] (statuses id)))
        "a failed start writes the :error status")
    (is (some? (finished/lookup id)) "and leaves a failed record")
    (is (not (spawn/recyclable-end? nil)))))

(deftest two-dispatches-to-an-errored-ling-recycle-it-once
  (let [id      "fx-ab-race"
        made    (atom 0)
        go      (promise)
        fast    (fn []
                  (let [done? (atom false) st (atom :session/idle)]
                    (reify agentic/IAgenticLoop
                      (session-state [_] (ss/agent-session-state @st))
                      (start! [this _]
                        (when-not (run-guard/claim! id this #(not @done?))
                          (throw (ex-info "already running" {:error/type :loop/already-running})))
                        (reset! done? true) (reset! st :session/done)
                        {:session-id "f"})
                      (send-message! [_ _] (if @done? {:sent? false :reason :not-running}
                                               {:sent? true :queued? true}))
                      (collect-response! [_ _] {:result "ok"})
                      (abort! [_] {:aborted? true})
                      (cost [_] {:total-cost-usd 0.0 :turns 1})
                      (transcript [_] []))))
        backend (adapter/make-agentic-loop-backend
                 (fn [_ _] (let [n (swap! made inc)]
                             (if (= 1 n) (errored-loop) (do (when (= 2 n) @go) (fast)))))
                 :test #{})
        ctx     {:id id :cwd "/wt" :parent-id "coordinator:R"}]
    (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0})
    (headless/headless-dispatch! backend ctx {:task "a" :task-id "t-a"})
    (headless/headless-dispatch! backend ctx {:task "b" :task-id "t-b"})
    (Thread/sleep 100)
    (deliver go true)
    (is (wait-until #(= 2 (+ (count (events-of :headless/dispatch-completed id))
                             (count (events-of :headless/dispatch-failed id))))))
    (is (= 2 @made) "one recycle: no run is started after the clean end")
    (is (= 1 (count (events-of :headless/dispatch-completed id))))
    (is (= [:ling/run-finished]
           (mapv :error/type (events-of :headless/dispatch-failed id)))
        "the second dispatch is refused for the clean run")
    (is (= :clean (spawn/end-class (finished/lookup id)))
        "the clean run's record is kept")))

(deftest two-dispatches-to-an-idle-ling-start-it-once
  (let [id      "fx-idle-twice"
        starts  (atom 0)
        sent    (atom [])
        backend (adapter/make-agentic-loop-backend
                 (fn [_ _]
                   (let [st (atom :session/idle) done? (atom false)]
                     (reify agentic/IAgenticLoop
                       (session-state [_] (ss/agent-session-state @st))
                       (start! [this _]
                         (when-not (run-guard/claim! id this #(not @done?))
                           (throw (ex-info "already running" {:error/type :loop/already-running})))
                         (swap! starts inc)
                         (Thread/sleep 200)
                         (reset! st :session/running)
                         {:session-id "i"})
                       (send-message! [_ m] (swap! sent conj m) {:sent? true :queued? true})
                       (collect-response! [_ _]
                         (Thread/sleep 300) (reset! done? true) (reset! st :session/done)
                         {:result "ok"})
                       (abort! [_] {:aborted? true})
                       (cost [_] {:total-cost-usd 0.0 :turns 1})
                       (transcript [_] []))))
                 :test #{})
        ctx     {:id id :cwd "/wt" :parent-id "coordinator:R"}]
    (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0})
    (headless/headless-dispatch! backend ctx {:task "a" :task-id "t-a"})
    (headless/headless-dispatch! backend ctx {:task "b" :task-id "t-b"})
    (is (wait-until #(seq (events-of :headless/dispatch-completed id))))
    (Thread/sleep 100)
    (is (= 1 @starts) "one start! on the one idle loop")
    (is (= 1 (count @sent)) "the other message is queued into the live run")
    (is (empty? (events-of :headless/dispatch-failed id)))))

(deftest the-run-lock-entry-is-removed-when-the-ling-is-killed
  (let [id      "fx-lock-kill"
        backend (adapter/make-agentic-loop-backend
                 (fn [_ _] (stub-loop {:result "ok"})) :test #{})
        ctx     {:id id :cwd "/wt"}]
    (testing "reentrant holds keep the entry until the outermost leaves"
      (finished/with-run-lock id
        (fn []
          (finished/with-run-lock id (fn [] (is (finished/run-lock-entry? id))))
          (is (finished/run-lock-entry? id) "the inner release keeps it")))
      (is (not (finished/run-lock-entry? id)) "the outermost release drops it"))
    (headless/headless-spawn! backend ctx {:task "t" :first-turn-grace-ms 0})
    (is (wait-until #(finished/lookup id)))
    (is (not (finished/run-lock-entry? id)) "no entry outlives the run")
    (let [hold    (promise)
          release (promise)
          holder  (future (finished/with-run-lock id (fn [] (deliver hold true) @release)))]
      @hold
      (finished/drop-run-lock! id)
      (is (finished/run-lock-entry? id) "a lock in use is never dropped")
      (deliver release true)
      @holder)
    (headless/headless-kill! backend ctx)
    (is (not (finished/run-lock-entry? id)) "the kill leaves no entry")))

(deftest a-dispatch-to-a-ling-whose-spawned-run-finished-is-refused
  (let [made    (atom [])
        backend (adapter/make-agentic-loop-backend
                 (fn [id cfg] (swap! made conj [id cfg])
                   (stub-loop {:result "done" :chat-point {:run-id "run-lz-1"}}))
                 :test #{})
        ctx     {:id "lz-polish" :cwd "/wt/owner" :parent-id "coordinator:47084"}]
    (headless/headless-spawn! backend ctx {:task "polish" :first-turn-grace-ms 0})
    (is (wait-until #(finished/lookup "lz-polish")) "the spawned run finished")
    (let [r (refusal #(headless/headless-dispatch! backend ctx {:task "feedback from c4d7" :task-id "t-n"}))]
      (is (some? r) "the nudge is refused, not routed")
      (is (= :ling/run-finished (get-in r [:data :error])))
      (is (= "run-lz-1" (get-in r [:data :run-id])) "names the finished run")
      (is (= "coordinator:47084" (get-in r [:data :parent-id])) "names its parent coordinator")
      (is (= {:run_id "run-lz-1"} (get-in r [:data :resume])))
      (is (str/includes? (:message r) "agent spawn") "names the resume path")
      (is (str/includes? (:message r) "run-lz-1")))
    (Thread/sleep 50)
    (is (= 1 (count @made)) "no second loop was built in the ling's worktree")))

(deftest an-early-refusal-writes-the-ended-runs-status-back
  (let [made    (atom 0)
        backend (adapter/make-agentic-loop-backend
                 (fn [_ _] (swap! made inc) (stub-loop {:result "ok"}))
                 :test #{})
        ctx     {:id "ling-d" :cwd "/tmp"}]
    (headless/headless-spawn! backend ctx {})
    (headless/headless-dispatch! backend ctx {:task "first" :task-id "t-1"})
    (is (wait-until #(finished/lookup "ling-d")))
    (is (wait-until #(seq (events-of :headless/dispatch-completed "ling-d"))))
    (reset! seen [])
    (is (= :ling/run-finished
           (get-in (refusal #(headless/headless-dispatch! backend ctx {:task "again" :task-id "t-2"}))
                   [:data :error])))
    (is (= [:idle] (statuses "ling-d"))
        "the refusal set the row back to the clean run's :idle through the status port")
    (is (= 1 @made))))

(deftest only-the-spawning-parent-may-run-a-finished-name-again
  (let [backend (adapter/make-agentic-loop-backend
                 (fn [_ _] (stub-loop {:result "done"})) :test #{})
        ctx     {:id "lz-owned" :cwd "/wt/owner" :parent-id "coordinator:A"}]
    (headless/headless-spawn! backend ctx {:task "t" :first-turn-grace-ms 0})
    (is (wait-until #(finished/lookup "lz-owned")))
    (testing "another coordinator is refused"
      (let [r (refusal #(headless/headless-spawn! backend (assoc ctx :parent-id "coordinator:B" :cwd "/wt/other")
                                                  {:first-turn-grace-ms 0}))]
        (is (= :ling/name-owned (get-in r [:data :error])))
        (is (= "coordinator:A" (get-in r [:data :parent-id])))))
    (testing "the spawning parent may"
      (is (= "lz-owned" (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0}))))))

(deftest respawn-refusal-is-pure
  (is (= :ling/name-live (get-in (spawn/respawn-refusal "a" true nil "p") [:data :error])))
  (is (nil? (spawn/respawn-refusal "a" false nil "p")))
  (is (nil? (spawn/respawn-refusal "a" false {:parent-id "p"} "p")))
  (is (nil? (spawn/respawn-refusal "a" false {} "q")) "a run with no parent binds no owner")
  (is (= :ling/name-owned (get-in (spawn/respawn-refusal "a" false {:parent-id "p"} "q") [:data :error]))))

(deftest every-ending-has-one-class
  (let [class-of (fn [result] (spawn/end-class (spawn/finished-run result nil nil)))]
    (testing "clean ends are refused and leave the row :idle"
      (doseq [r [{:result "ok"} {:max-turns? true} {:constraint {:kind :budget}}
                 {:repeat-break? true}]]
        (is (= :clean (class-of r)) (pr-str r))
        (is (not (spawn/recyclable-end? (spawn/finished-run r nil nil))))
        (is (= :idle (spawn/ended-slave-status (spawn/finished-run r nil nil))))))
    (testing "a deliberate kill is refused and leaves the row to its killer"
      (let [rec (spawn/finished-run {:aborted? true :killed-by :coordinator} nil nil)]
        (is (= :killed (spawn/end-class rec)))
        (is (not (spawn/recyclable-end? rec)))
        (is (nil? (spawn/ended-slave-status rec)))
        (is (not (contains? (:data (spawn/finished-run-refusal "x" rec)) :slave-status)))))
    (testing "involuntary ends are recyclable and show :error"
      (doseq [r [{:error true} {:timeout true}
                 {:aborted? true :killed-by :session-registry}
                 {:aborted? true :tool-calls-made 3}
                 {:empty-reply? true :error/type :empty-reply}
                 {:empty-final-reply? true :error/type :empty-final-reply}
                 {:error true :error/type :context-overflow}]]
        (is (= :failed (class-of r)) (pr-str r))
        (is (spawn/recyclable-end? (spawn/finished-run r nil nil)) (pr-str r))
        (is (= :error (spawn/ended-slave-status (spawn/finished-run r nil nil))))))
    (testing "the class agrees with the kill rule and the exit shout"
      (is (spawn/killed? {:aborted? true :killed-by :coordinator}))
      (is (not (spawn/killed? {:aborted? true :killed-by :session-registry}))))
    (is (nil? (spawn/end-class {})) "no termination, no class")
    (is (= :idle (spawn/ended-slave-status {})))))

(deftest ss-reply-reports-a-refused-nudge-as-not-ok
  ;; The text hive-mcp's handle-dispatch answers for a refused dispatch: its
  ;; own wrapper message, then the root cause (the adapter's refusal).
  (let [refusal (:message (spawn/finished-run-refusal "x" {:run-id "r1" :parent-id "coordinator:A"}))
        host    (response/mcp-error (str "Failed to dispatch: Failed to dispatch to ling: " refusal))
        port    {:pending-ask? (constantly false)
                 :respond!     (fn [_ _] {:routed :respond :ok true})
                 :nudge!       (fn [_ _] (api/nudge-outcome host))}
        r       (api/reply! port {:to "x" :message "hi"})]
    (is (false? (:ok r)))
    (is (str/includes? (:error r) "finished its run r1"))
    (is (str/includes? (:error r) "resume={run_id: r1}")))
  (is (true? (:ok (api/nudge-outcome (response/mcp-json {:success true}))))))

(defn- racing-loop
  "A loop whose run is still claimed live (LIVE?, an atom) when a dispatch
   checks it, but whose session reads STATE (an atom of a session kw). Its
   send-message! ends the run first when END-ON-SEND? is set: the message
   arrives as the final turn closes."
  [agent-id live? state end-on-send?]
  (let [lp (reify agentic/IAgenticLoop
             (session-state [_] (ss/agent-session-state @state))
             (start! [_ _] (throw (ex-info "an ended run was restarted" {})))
             (send-message! [_ _]
               (when end-on-send? (reset! state :session/done) (reset! live? false))
               {:sent? false :reason :not-running})
             (collect-response! [_ _] {:result "never"})
             (abort! [_] {:aborted? true})
             (cost [_] {:total-cost-usd 0.0 :turns 1})
             (transcript [_] []))]
    (run-guard/claim! agent-id lp #(deref live?))
    lp))

(deftest a-dispatch-that-races-the-final-turn-starts-no-new-run
  ;; The run ends with no record and no last result within the bounded wait
  ;; (bb-agentic's finish-run! window): the dispatch is refused as the
  ;; retryable :ling/run-finalizing, never as a clean finish, and no status
  ;; is written (the run's own end writes the row).
  (doseq [[label state end-on-send?] [["loop already :done when stepped" :session/done false]
                                      ["loop refuses the message as it finishes" :session/running true]]]
    (testing label
      (run-guard/reset-all!) (finished/reset-all!) (reset! seen [])
      (let [made    (atom 0)
            backend (adapter/make-agentic-loop-backend
                     (fn [_ _] (swap! made inc) (stub-loop {:result "new run"})) :test #{})
            live?   (atom true)
            st      (atom state)
            _       (racing-loop "lz-race" live? st end-on-send?)
            r       (headless/headless-dispatch! backend {:id "lz-race" :cwd "/wt"
                                                          :parent-id "coordinator:R"}
                                                 {:task "reply" :task-id "t-r"
                                                  :run-end-wait-ms 100})]
        (is (:dispatched r) "the check passed: the run was still claimed live")
        (when-not end-on-send? (reset! live? false))
        (is (wait-until #(seq (events-of :headless/dispatch-failed "lz-race")))
            "the late refusal is announced to the caller as a failed dispatch")
        (let [[failed] (events-of :headless/dispatch-failed "lz-race")]
          (is (= :ling/run-finalizing (:error/type failed)) (pr-str failed))
          (is (str/includes? (str (:error-message failed)) "is finishing its run"))
          (is (str/includes? (str (:error-message failed)) "Send it again")
              "it tells the caller to retry")
          (is (not (str/includes? (str (:error-message failed)) "has finished its run"))
              "an unknown end is not announced as a clean finish")
          (is (= "t-r" (:task-id failed)) "for the dispatch that was refused"))
        (Thread/sleep 50)
        (is (empty? (statuses "lz-race")) "no status is written for an unknown end")
        (is (empty? (events-of :headless/dispatch-completed "lz-race"))
            "nothing is announced as a completed dispatch")
        (is (zero? @made) "no loop was built for the reply")
        (is (nil? (finished/lookup "lz-race")) "the refusal records no run of its own")
        (is (nil? (run-guard/live "lz-race")) "nothing holds the name")))))

(deftest an-involuntarily-ended-run-is-recycled-by-a-dispatch
  (doseq [[label result] [["a crash" {:error true :error-message "boom"}]
                          ["a session-registry eviction" {:aborted? true :killed-by :session-registry
                                                          :tool-calls-made 2}]
                          ["empty replies" {:empty-reply? true :error/type :empty-reply}]
                          ["an empty final reply" {:empty-final-reply? true
                                                   :error/type :empty-final-reply}]]]
    (testing label
      (run-guard/reset-all!) (finished/reset-all!) (reset! seen [])
      (let [made    (atom 0)
            id      (str "lz-inv-" (count label))
            backend (spawned-and-ended id result made)]
        (is (spawn/recyclable-end? (finished/lookup id)))
        (is (wait-until #(seq (statuses id))))
        (is (= [:error] (statuses id)) "the failed run's row shows :error")
        (is (:dispatched (headless/headless-dispatch! backend {:id id :cwd "/wt"}
                                                      {:task "retry" :task-id "t-2"})))
        (is (wait-until #(= 2 @made)) "the ling was recycled into a new run")))))

(deftest a-deliberately-killed-run-is-refused-and-its-row-left-alone
  (let [made    (atom 0)
        backend (spawned-and-ended "lz-killed" {:aborted? true :killed-by :coordinator} made)]
    (Thread/sleep 50)
    (reset! seen [])
    (let [r (refusal #(headless/headless-dispatch! backend {:id "lz-killed" :cwd "/wt"}
                                                    {:task "again" :task-id "t-2"}))]
      (is (= :ling/run-finished (get-in r [:data :error])))
      (is (= :coordinator (get-in r [:data :killed-by])))
      (is (not (contains? (:data r) :slave-status))))
    (Thread/sleep 50)
    (is (empty? (statuses "lz-killed")) "the killer's row is never overwritten")
    (is (= 1 @made))))

(deftest a-cleanly-ended-run-is-refused-with-its-status
  (doseq [[label result] [["completion" {:result "done"}] ["a turn limit" {:max-turns? true}]]]
    (testing label
      (run-guard/reset-all!) (finished/reset-all!) (reset! seen [])
      (let [made    (atom 0)
            id      (str "lz-clean-" (count label))
            backend (spawned-and-ended id result made)]
        (is (wait-until #(seq (statuses id))))
        (reset! seen [])
        (let [r (refusal #(headless/headless-dispatch! backend {:id id :cwd "/wt"}
                                                        {:task "again" :task-id "t-2"}))]
          (is (= :ling/run-finished (get-in r [:data :error])))
          (is (= :idle (get-in r [:data :slave-status]))))
        (is (= [:idle] (statuses id)))
        (Thread/sleep 50)
        (is (= 1 @made))))))

(deftest a-run-that-ended-after-a-parentless-dispatch-keeps-its-spawner
  (let [backend (adapter/make-agentic-loop-backend
                 (fn [_ _] (stub-loop {:result "ok"})) :test #{})]
    (headless/headless-spawn! backend {:id "lz-idle" :cwd "/wt/a" :parent-id "coordinator:A"}
                              {:first-turn-grace-ms 0})
    (headless/headless-dispatch! backend {:id "lz-idle" :cwd "/wt/a"} {:task "work" :task-id "t-1"})
    (is (wait-until #(finished/lookup "lz-idle")))
    (is (= "coordinator:A" (:parent-id (finished/lookup "lz-idle"))))
    (let [r (refusal #(headless/headless-dispatch! backend {:id "lz-idle" :cwd "/wt/a"}
                                                    {:task "again" :task-id "t-2"}))]
      (is (= "coordinator:A" (get-in r [:data :parent-id])))
      (is (= :idle (get-in r [:data :slave-status])) "the row keeps the ended run's status"))
    (is (= :ling/name-owned
           (get-in (refusal #(headless/headless-spawn! backend {:id "lz-idle" :cwd "/wt/b"
                                                                :parent-id "coordinator:B"}
                                                       {:first-turn-grace-ms 0}))
                   [:data :error]))
        "another coordinator may not take the name")))

(defn- snapshot-racing-loop
  "A loop claimed live (LIVE?) when a dispatch checks it, :session/done when
   the dispatch steps it, whose own last result (IResultSnapshot) is LAST:
   the run ended in that window and no finished-run record is written yet."
  [agent-id live? last]
  (let [lp (reify
             agentic/IAgenticLoop
             (session-state [_] (ss/agent-session-state :session/done))
             (start! [_ _] (throw (ex-info "an ended run was restarted" {})))
             (send-message! [_ _] {:sent? false :reason :not-running})
             (collect-response! [_ _] last)
             (abort! [_] {:aborted? true})
             (cost [_] {:total-cost-usd 0.0 :turns 1})
             (transcript [_] [])
             snapshot/IResultSnapshot
             (last-result [_] last))]
    (run-guard/claim! agent-id lp #(deref live?))
    lp))

(deftest a-dispatch-racing-an-ended-run-judges-it-by-its-last-result
  (doseq [[label last recycled? status]
          [["an eviction is recycled" {:aborted? true :killed-by :session-registry} true nil]
           ["a crash is recycled" {:error true :error-message "boom"} true nil]
           ["a clean end is refused, row back to :idle" {:result "ok"} false [:idle]]
           ["a deliberate kill is refused, row left to its killer"
            {:aborted? true :killed-by :coordinator} false []]]]
    (testing label
      (run-guard/reset-all!) (finished/reset-all!) (reset! seen [])
      (let [made    (atom 0)
            backend (adapter/make-agentic-loop-backend
                     (fn [_ _] (swap! made inc) (stub-loop {:result "new run"})) :test #{})
            live?   (atom true)
            id      (str "lz-snap-" (count label))
            _       (snapshot-racing-loop id live? last)
            r       (headless/headless-dispatch! backend {:id id :cwd "/wt" :parent-id "coordinator:S"}
                                                 {:task "reply" :task-id "t-s"})]
        (is (:dispatched r) "the check passed: the run was still claimed live")
        (reset! live? false)
        (if recycled?
          (do (is (wait-until #(seq (events-of :headless/dispatch-completed id)))
                  "the recycled run completed the dispatch")
              (is (= 1 @made) "one new run was made")
              (is (empty? (events-of :headless/dispatch-failed id))))
          (do (is (wait-until #(seq (events-of :headless/dispatch-failed id)))
                  "the late refusal is a failed dispatch")
              (is (str/includes? (str (:error-message (first (events-of :headless/dispatch-failed id))))
                                 "has finished its run"))
              (Thread/sleep 50)
              (is (= status (statuses id)))
              (is (zero? @made) "no run was made")
              (is (empty? (events-of :headless/dispatch-completed id)))))))))

(defn- held-loop
  "A loop that runs until END is delivered: start! makes it :session/running,
   collect-response! waits for END. Its session turns :session/done when
   DONE? is set, before END is delivered (the window between a bb run's
   :done and its delivered result). Its last result is nil until END."
  [done? end]
  (let [state (atom :session/idle)]
    (reify
      agentic/IAgenticLoop
      (session-state [_] (ss/agent-session-state (if @done? :session/done @state)))
      (start! [_ _] (reset! state :session/running) {:session-id "held"})
      (send-message! [_ _] {:queued? false :reason :not-running})
      (collect-response! [_ _] @end)
      (abort! [_] {:aborted? true})
      (cost [_] {:total-cost-usd 0.0 :turns 1})
      (transcript [_] [])
      snapshot/IResultSnapshot
      (last-result [_] (when (realized? end) @end)))))

(deftest a-dispatch-after-a-recycled-run-ended-cleanly-is-refused
  (let [made    (atom 0)
        done?   (atom false)
        live?   (atom true)
        end     (promise)
        loops   (atom [])
        backend (adapter/make-agentic-loop-backend
                 (fn [_ _]
                   (if (= 1 (swap! made inc))
                     (stub-loop {:error true :error-message "crash"})
                     (let [l (held-loop done? end)] (swap! loops conj l) l)))
                 :test #{})
        id      "lz-recycled"
        ctx     {:id id :cwd "/wt" :parent-id "coordinator:Q"}]
    (headless/headless-spawn! backend ctx {:task "t" :first-turn-grace-ms 0})
    (is (wait-until #(spawn/recyclable-end? (finished/lookup id))) "run 1 crashed")
    (is (:dispatched (headless/headless-dispatch! backend ctx {:task "retry" :task-id "t-2"})))
    (is (wait-until #(= 2 @made)) "D1 recycled the ling into run 2")
    (is (wait-until #(nil? (finished/lookup id))) "run 1's record was dropped when run 2 began")
    (let [run2 (first @loops)]
      (is (wait-until #(= :session/running (:adt/variant (agentic/session-state run2)))))
      (run-guard/claim! id run2 #(deref live?))
      (reset! seen [])
      (testing "D2 passes the check while run 2 is live"
        (is (:dispatched (headless/headless-dispatch! backend ctx {:task "late" :task-id "t-3" :run-end-wait-ms 100})))))
    ;; Run 2 ends cleanly: :done and released, its result not yet delivered.
    (reset! done? true)
    (reset! live? false)
    (testing "the stale recyclable record of run 1 starts no run 3"
      (is (wait-until #(seq (events-of :headless/dispatch-failed id))))
      (is (= "t-3" (:task-id (first (events-of :headless/dispatch-failed id)))))
      (is (= 2 @made)))
    (deliver end {:result "done"})
    (is (wait-until #(seq (events-of :headless/dispatch-completed id))))
    (is (wait-until #(= :completed (:termination (finished/lookup id))))
        "run 2's own end is recorded once its result is delivered")
    (reset! seen [])
    (testing "a dispatch after run 2's recorded clean end is refused at once"
      (is (= :ling/run-finished
             (get-in (refusal #(headless/headless-dispatch! backend ctx {:task "x" :task-id "t-4"}))
                     [:data :error])))
      (is (= 2 @made)))))

(deftest a-late-end-of-a-replaced-run-is-not-recorded
  (let [old (Object.) new (Object.)]
    (finished/begin-run! "lz-tok" old)
    (finished/begin-run! "lz-tok" new)
    (finished/record-run! "lz-tok" new {:termination :completed})
    (finished/record-run! "lz-tok" old {:termination :error})
    (is (= :completed (:termination (finished/lookup "lz-tok"))) "the old run cannot overwrite it")
    (is (= :completed (:termination (finished/lookup-run "lz-tok" new))))
    (is (nil? (finished/lookup-run "lz-tok" old)) "the record is not the old loop's")
    (is (= :completed (:termination (finished/lookup-run "lz-tok" (Object.))))
        "a loop no run was begun for reads the record as lookup does")))

(defn- crashing-loop
  "A loop whose run, once started, answers its first collect with TIMED-OUT
   (a promise) and its next with CRASHED (a promise). Its session reads
   STATE (an atom of a session kw); its cost reports 7 turns."
  [state timed-out crashed]
  (let [collects (atom 0)]
    (reify agentic/IAgenticLoop
      (session-state [_] (ss/agent-session-state @state))
      (start! [_ _] (reset! state :session/running) {:session-id "crashing"})
      (send-message! [_ _] {:queued? false :reason :not-running})
      (collect-response! [_ _] (if (= 1 (swap! collects inc)) @timed-out @crashed))
      (abort! [_] {:aborted? true})
      (cost [_] {:total-cost-usd 0.7 :turns 7 :tool-calls 7})
      (transcript [_] []))))

(defn- clean-loop
  "A loop that ends its run cleanly the moment it starts; its cost reports 3
   turns."
  []
  (let [state (atom (ss/agent-session-state :session/idle))]
    (reify agentic/IAgenticLoop
      (session-state [_] @state)
      (start! [_ _] (reset! state (ss/agent-session-state :session/done)) {:session-id "clean"})
      (send-message! [_ _] {:queued? false :reason :not-running})
      (collect-response! [_ _] {:result "ok" :turns 3})
      (abort! [_] {:aborted? true})
      (cost [_] {:total-cost-usd 0.3 :turns 3 :tool-calls 3})
      (transcript [_] []))))

(deftest a-late-end-of-an-idle-started-run-is-its-own-loops
  ;; D1 starts idle loop L, whose run crashes; D2 recycles the ling into L2
  ;; before D1 records L's end; L2 ends cleanly. D1's late crash must be
  ;; recorded (and costed) as L's, not stamped with L2's run token, so D3
  ;; is refused after L2's clean end instead of starting a third run.
  (let [made      (atom 0)
        l-state   (atom :session/idle)
        timed-out (promise)
        crashed   (promise)
        backend   (adapter/make-agentic-loop-backend
                   (fn [_ _] (if (= 1 (swap! made inc))
                               (crashing-loop l-state timed-out crashed)
                               (clean-loop)))
                   :test #{})
        id        "lz-idle-race"
        ctx       {:id id :cwd "/wt" :parent-id "coordinator:I"}]
    (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0})
    (is (:dispatched (headless/headless-dispatch! backend ctx {:task "d1" :task-id "t-1"})))
    (is (wait-until #(= :session/running @l-state)) "D1 started L's run")
    (reset! l-state :session/errored)
    (is (:dispatched (headless/headless-dispatch! backend ctx {:task "d2" :task-id "t-2"})))
    (is (wait-until #(some (fn [p] (= "t-2" (:task-id p)))
                           (events-of :headless/dispatch-completed id)))
        "D2 recycled the ling into L2, which ended cleanly")
    (is (= 2 @made))
    (is (= :completed (:termination (finished/lookup id))) "L2's clean end is recorded")
    (deliver timed-out {:timeout true})
    (is (wait-until #(seq (events-of :headless/dispatch-timed-out id))))
    (testing "D1's costs are read from L, the loop that ran it"
      (is (= 7 (:turns (first (events-of :headless/dispatch-timed-out id)))))
      (is (= 7 (:tool-calls (first (events-of :headless/dispatch-timed-out id))))))
    (deliver crashed {:error true :error-message "boom"})
    (is (wait-until #(some (fn [p] (= "t-1" (:task-id p)))
                           (events-of :headless/dispatch-failed id)))
        "D1 announces L's crash")
    (Thread/sleep 50)
    (is (= :completed (:termination (finished/lookup id)))
        "L's late crash does not overwrite L2's clean record")
    (testing "D3 after L2's clean end is refused"
      (is (= :ling/run-finished
             (get-in (refusal #(headless/headless-dispatch! backend ctx {:task "d3" :task-id "t-3"}))
                     [:data :error])))
      (Thread/sleep 50)
      (is (= 2 @made) "no third run was started"))))

(defn- finalizing-loop
  "A :session/done loop whose end is recorded only once END is delivered
   (its last result is nil until then): bb-agentic's finish-run! window."
  [end]
  (reify
    agentic/IAgenticLoop
    (session-state [_] (ss/agent-session-state :session/done))
    (start! [_ _] (throw (ex-info "an ended run was restarted" {})))
    (send-message! [_ _] {:sent? false :reason :not-running})
    (collect-response! [_ _] @end)
    (abort! [_] {:aborted? true})
    (cost [_] {:total-cost-usd 0.0 :turns 1})
    (transcript [_] [])
    snapshot/IResultSnapshot
    (last-result [_] (when (realized? end) @end))))

(deftest a-dispatch-in-the-finalize-window-waits-for-the-runs-end
  (doseq [[label last refused?] [["a clean end is refused once it lands" {:result "ok"} true]
                                 ["a crash is recycled once it lands" {:error true :error-message "boom"} false]]]
    (testing label
      (run-guard/reset-all!) (finished/reset-all!) (reset! seen [])
      (let [made    (atom 0)
            backend (adapter/make-agentic-loop-backend
                     (fn [_ _] (swap! made inc) (stub-loop {:result "new run"})) :test #{})
            live?   (atom true)
            end     (promise)
            id      (str "lz-fin-" (count label))
            lp      (finalizing-loop end)
            _       (run-guard/claim! id lp #(deref live?))
            r       (headless/headless-dispatch! backend {:id id :cwd "/wt"}
                                                 {:task "reply" :task-id "t-f"
                                                  :run-end-wait-ms 3000})]
        (is (:dispatched r))
        (reset! live? false)
        (Thread/sleep 100)
        (deliver end last)
        (if refused?
          (do (is (wait-until #(seq (events-of :headless/dispatch-failed id))))
              (is (= :ling/run-finished
                     (:error/type (first (events-of :headless/dispatch-failed id))))
                  "judged as the clean end it was, not as finalizing")
              (is (zero? @made)))
          (do (is (wait-until #(seq (events-of :headless/dispatch-completed id))))
              (is (= 1 @made) "the crashed run was recycled")))))))

(deftest a-dispatch-to-a-registered-finalizing-run-is-refused-as-retryable
  (let [end     (promise)
        backend (adapter/make-agentic-loop-backend (fn [_ _] (finalizing-loop end)) :test #{})
        ctx     {:id "lz-fin-reg" :cwd "/wt" :parent-id "coordinator:F"}]
    (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0})
    (reset! seen [])
    (let [t0 (System/currentTimeMillis)
          r  (headless/headless-dispatch! backend ctx {:task "x" :task-id "t-x"
                                                        :run-end-wait-ms 400})]
      (is (:dispatched r))
      (is (< (- (System/currentTimeMillis) t0) 300)
          "the caller's thread (the MCP request) does not wait for the run's end")
      (is (wait-until #(seq (events-of :headless/dispatch-failed "lz-fin-reg"))))
      (is (>= (- (System/currentTimeMillis) t0) 400) "the dispatch future waited the bounded window")
      (let [[failed] (events-of :headless/dispatch-failed "lz-fin-reg")]
        (is (= :ling/run-finalizing (:error/type failed)) (pr-str failed))
        (is (= "t-x" (:task-id failed)))
        (is (str/includes? (str (:error-message failed)) "Send it again"))))
    (is (empty? (statuses "lz-fin-reg")) "no status is written")
    (testing "once its end lands, the same dispatch is judged by it"
      (deliver end {:result "ok"})
      (is (= :ling/run-finished
             (get-in (refusal #(headless/headless-dispatch! backend ctx {:task "x" :task-id "t-y"}))
                     [:data :error]))))))

(defn- guarded-loop
  "A loop that claims ID through run-guard on start! (and throws
   :loop/already-running when another live loop holds it, as bb-agentic
   does), queues messages while running, and ends with @FINISH. CLAIMED is
   delivered once it holds the id."
  [id finish claimed]
  (let [state (atom :session/idle) done? (atom false) inbox (atom [])]
    (reify agentic/IAgenticLoop
      (session-state [_] (ss/agent-session-state @state))
      (start! [this _]
        (when-not (run-guard/claim! id this #(not @done?))
          (throw (ex-info (str "agent " id " already has a running loop")
                          {:error/type :loop/already-running :agent-id id})))
        (reset! state :session/running)
        (when claimed (deliver claimed true))
        {:session-id "g"})
      (send-message! [_ m]
        (if @done? {:sent? false :reason :not-running} (do (swap! inbox conj m) {:sent? true :queued? true})))
      (collect-response! [_ _] (let [r @finish] (reset! done? true) (reset! state :session/done) r))
      (abort! [_] {:aborted? true})
      (cost [_] {:total-cost-usd 0.0 :turns 1})
      (transcript [_] @inbox))))

(deftest concurrent-recycles-start-one-run-and-keep-its-clean-end
  ;; Two dispatches reach an errored ling together and both would recycle
  ;; it. Only one run starts; the other dispatch's task goes into that run's
  ;; inbox. The live run's clean end is recorded, and a later dispatch is
  ;; refused as finished instead of starting a duplicate run.
  (let [id      "lz-dup"
        e-state (atom :session/errored)
        errored (reify agentic/IAgenticLoop
                  (session-state [_] (ss/agent-session-state @e-state))
                  (start! [_ _] {:session-id "e"})
                  (send-message! [_ _] {:sent? false :reason :not-running})
                  (collect-response! [_ _] {:error true})
                  (abort! [_] {:aborted? true})
                  (cost [_] {:total-cost-usd 0.0 :turns 0})
                  (transcript [_] []))
        made    (atom 0) go (promise) claimed (promise) finish (promise)
        la      (atom nil)
        started (atom nil)
        backend (adapter/make-agentic-loop-backend
                 (fn [_ cfg]
                   (let [n (swap! made inc)]
                     (if (= 1 n)
                       errored
                       (do @go
                           (reset! started (:task cfg))
                           (reset! la (guarded-loop id finish claimed)) @la))))
                 :test #{})
        ctx     {:id id :cwd "/wt" :parent-id "coordinator:X"}]
    (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0})
    (is (:dispatched (headless/headless-dispatch! backend ctx {:task "a" :task-id "t-a"})))
    (is (:dispatched (headless/headless-dispatch! backend ctx {:task "b" :task-id "t-b"})))
    (deliver go true)
    (is (deref claimed 3000 false) "one recycled run started")
    ;; The two dispatch futures race for the run lock: either task may start
    ;; the run, and the other one is the task queued into its inbox.
    (is (contains? #{"a" "b"} @started) "the recycled run started with one dispatch's task")
    (is (wait-until #(= [({"a" "b" "b" "a"} @started)] (seq (agentic/transcript @la))))
        "the other dispatch's task went into the live run's inbox")
    (is (= 2 @made) "no second loop was built for the second dispatch")
    (is (empty? (events-of :headless/dispatch-failed id)) "no dispatch failed")
    (is (nil? (finished/lookup id)) "no failed record was written while the run is live")
    (deliver finish {:result "ok"})
    (is (wait-until #(seq (events-of :headless/dispatch-completed id))) "the live run ended cleanly")
    (is (wait-until #(= :completed (:termination (finished/lookup id))))
        "its clean end is recorded")
    (is (= :ling/run-finished
           (get-in (refusal #(headless/headless-dispatch! backend ctx {:task "c" :task-id "t-c"}))
                   [:data :error]))
        "a later dispatch is refused as finished")
    (Thread/sleep 50)
    (is (= 2 @made) "no duplicate run was started")))

(deftest a-refused-start-leaves-the-live-runs-token-and-record
  ;; finished/start-run! whose start throws (run-guard refused it) rolls back
  ;; the token and the record: the live run's end is still recorded.
  (let [id   "lz-roll"
        live (Object.)
        lose (Object.)]
    (finished/start-run! id live (fn [] :started))
    (finished/record! id {:termination :error :error/type :x :loop-run (finished/run-of live)})
    (let [before (finished/lookup id)]
      (is (thrown? clojure.lang.ExceptionInfo
                   (finished/start-run! id lose
                                        #(throw (ex-info "already running"
                                                         {:error/type :loop/already-running})))))
      (is (= before (finished/lookup id)) "the record the refused start dropped is back"))
    (finished/record-run! id live {:termination :completed})
    (is (= :completed (:termination (finished/lookup id)))
        "the live run is still the current one, so its end is recorded")
    (finished/record-run! id lose {:termination :error})
    (is (= :completed (:termination (finished/lookup id)))
        "the refused loop's token is no run's current one")))
