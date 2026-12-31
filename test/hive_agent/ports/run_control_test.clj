(ns hive-agent.ports.run-control-test
  "Conformance suite for the run-control ports, exercised against an in-memory
   fake. `run-control-suite` is the reusable part: point it at a constructor for
   any implementation — the headless adapter, a remote provider — and the same
   assertions apply. The fake exists so the ports are proved satisfiable and the
   two invariants are proved EXPRESSIBLE before any real adapter is written."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-agent.ports.run-control :as rc]))

;; =============================================================================
;; Fake — a stub behind the ports, never a with-redefs
;; =============================================================================

(defn- fake-state []
  (atom {:runs {} :entries [] :cleaned #{}}))

(defn- append-entry [st agent-id turn]
  (update st :entries conj {:transcript/agent-id agent-id :transcript/turn turn}))

(defrecord FakeRunControl [state]
  rc/IRunSubmit
  (submit! [_ run-spec]
    (if-not (rc/valid-run-spec? run-spec)
      (r/err :run/invalid-spec {:spec run-spec})
      (let [id (str "run-" (count (:runs @state)))
            h  {:run/id id
                :run/adapter (:run/adapter run-spec :fake)
                :run/transcript-ref {:agent-id (:run/agent-id run-spec)
                                     :cursor (:run/resume-from run-spec {:turn 0})}}]
        (swap! state assoc-in [:runs id]
               {:handle h :state :queued :turn 0 :closed? false
                :agent-id (:run/agent-id run-spec)})
        (r/ok h))))

  rc/IRunObserve
  (observe-run [_ handle]
    (if-let [run (get-in @state [:runs (:run/id handle)])]
      (r/ok {:run/state (:state run) :run/cursor {:turn (:turn run)}})
      (r/err :run/unknown {:run/id (:run/id handle)})))

  rc/IRunAwait
  (await-run [this handle timeout-ms]
    (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
      (loop []
        (let [s (r/ok? (rc/observe-run this handle))
              status (:ok (rc/observe-run this handle))]
          (cond
            (not s) (r/err :run/unknown {:run/id (:run/id handle)})
            (rc/terminal? status)
            (let [run (get-in @state [:runs (:run/id handle)])]
              (r/ok (cond-> (assoc status :run/final-cursor {:turn (:turn run)})
                      (= :failed (:run/state status))
                      (assoc :run/error {:error/type :run/fake-failure}))))

            (< (System/currentTimeMillis) deadline)
            (do (Thread/sleep 1) (recur))

            ;; A timeout is not a terminal state — the run is still going.
            :else (r/err :run/timeout {:run/id (:run/id handle) :timeout-ms timeout-ms}))))))

  rc/IRunCancel
  (cancel! [this handle]
    (let [id (:run/id handle)]
      (if-not (get-in @state [:runs id])
        (r/err :run/unknown {:run/id id})
        (do (swap! state update-in [:runs id]
                   (fn [run]
                     (if (contains? rc/terminal-states (:state run))
                       run
                       ;; flush-before-terminal: close, THEN publish.
                       (assoc run :closed? true :state :cancelled))))
            (rc/observe-run this handle)))))

  rc/IRunCleanup
  (cleanup! [_ handle]
    (swap! state update :cleaned conj (:run/id handle))
    (r/ok nil)))

(defn- fake-run-control [] (->FakeRunControl (fake-state)))

(defn- advance!
  "Drive the fake forward one turn, writing a transcript entry."
  [rc-impl handle]
  (let [id (:run/id handle)]
    (swap! (:state rc-impl)
           (fn [st]
             (let [run (get-in st [:runs id])]
               (-> st
                   (append-entry (:agent-id run) (inc (:turn run)))
                   (assoc-in [:runs id] (assoc run :turn (inc (:turn run)) :state :running))))))))

(defn- finish!
  "Terminate the fake run the way an implementation MUST: close the transcript
   first, publish the terminal state second."
  [rc-impl handle terminal]
  (let [id (:run/id handle)]
    (swap! (:state rc-impl)
           (fn [st]
             (-> st
                 (assoc-in [:runs id :closed?] true)
                 (assoc-in [:runs id :state] terminal))))))

(defn- transcript-since
  "Stand-in for ITranscriptStore/transcript-since: entries strictly after cursor."
  [rc-impl agent-id cursor]
  (->> (:entries @(:state rc-impl))
       (filter #(and (= agent-id (:transcript/agent-id %))
                     (> (:transcript/turn %) (:turn cursor))))
       vec))

;; =============================================================================
;; The reusable suite
;; =============================================================================

(defn run-control-suite
  "Assertions every run-control implementation must satisfy. `ctl` implements
   the five ports; `drive!` advances a run one turn; `end!` terminates it;
   `since` reads the transcript after a cursor."
  [{:keys [ctl drive! end! since]}]
  (let [agent-id "caller-chosen-agent-alpha"
        spec {:run/agent-id agent-id :run/task "do the thing"}
        sub  (rc/submit! ctl spec)]
    (testing "submit! returns a valid handle and preserves the CALLER's agent-id"
      (is (r/ok? sub))
      (is (rc/valid-run-handle? (:ok sub)))
      (is (= agent-id (get-in sub [:ok :run/transcript-ref :agent-id]))
          "a rewritten agent-id would make the SPI host-bound"))
    (let [h (:ok sub)]
      (testing "observe-run polls without blocking and reports a non-terminal state"
        (drive! h)
        (let [st (rc/observe-run ctl h)]
          (is (r/ok? st))
          (is (rc/valid-run-status? (:ok st)))
          (is (not (rc/terminal? (:ok st))))
          (is (= 1 (get-in st [:ok :run/cursor :turn])))))
      (testing "a timeout is an err, not a terminal outcome"
        (let [res (rc/await-run ctl h 5)]
          (is (r/err? res))
          (is (= :run/timeout (:error res)))))
      (testing "await-run returns a terminal outcome, and flush-before-terminal holds"
        (drive! h)
        (end! h :succeeded)
        (let [out (:ok (rc/await-run ctl h 100))]
          (is (rc/valid-run-outcome? out))
          (is (rc/terminal? out))
          (is (= :succeeded (:run/state out)))
          (is (empty? (since agent-id (:run/final-cursor out)))
              "the transcript was committed and closed BEFORE the terminal state")))
      (testing "the caller-chosen id reaches persisted transcript entries unchanged"
        (let [entries (since agent-id {:turn 0})]
          (is (= 2 (count entries)) "both driven turns must be queryable by the caller's id")
          (is (= [agent-id agent-id] (mapv :transcript/agent-id entries)))))
      (testing "cleanup! releases host resources, never the transcript"
        (is (r/ok? (rc/cleanup! ctl h)))
        (is (r/ok? (rc/cleanup! ctl h)) "idempotent")
        (is (seq (since agent-id {:turn 0}))
            "the transcript outlives the run — it is the evidence")))))

;; =============================================================================
;; Tests
;; =============================================================================

(deftest fake-satisfies-every-port
  (let [ctl (fake-run-control)]
    (is (satisfies? rc/IRunSubmit ctl))
    (is (satisfies? rc/IRunAwait ctl))
    (is (satisfies? rc/IRunObserve ctl))
    (is (satisfies? rc/IRunCancel ctl))
    (is (satisfies? rc/IRunCleanup ctl))))

(deftest fake-passes-the-conformance-suite
  (let [ctl (fake-run-control)]
    (run-control-suite
     {:ctl    ctl
      :drive! (fn [h] (advance! ctl h))
      :end!   (fn [h terminal] (finish! ctl h terminal))
      :since  (fn [agent-id cursor] (transcript-since ctl agent-id cursor))})))

(deftest cancel-publishes-cancelled-after-the-flush
  (let [ctl (fake-run-control)
        h   (:ok (rc/submit! ctl {:run/agent-id "agent-beta" :run/task "long one"}))]
    (advance! ctl h)
    (let [st (:ok (rc/cancel! ctl h))]
      (is (= :cancelled (:run/state st)))
      (is (rc/terminal? st))
      (is (true? (get-in @(:state ctl) [:runs (:run/id h) :closed?]))
          "closed before :cancelled was published"))
    (testing "cancelling an already-terminal run reports the state it found"
      (let [again (:ok (rc/cancel! ctl h))]
        (is (= :cancelled (:run/state again)))))))

(deftest run-spec-refuses-a-host-bound-or-incomplete-spec
  (testing "agent-id and task are required"
    (is (not (rc/valid-run-spec? {:run/task "no agent id"})))
    (is (not (rc/valid-run-spec? {:run/agent-id "a"}))))
  (testing "resume-from is a BARE cursor, never a store"
    (is (rc/valid-run-spec? {:run/agent-id "a" :run/task "t" :run/resume-from {:turn 7}}))
    (is (not (rc/valid-run-spec? {:run/agent-id "a" :run/task "t" :run/resume-from {:store :x}})))))

(deftest terminal-states-are-exactly-the-three
  (is (= #{:succeeded :failed :cancelled} rc/terminal-states))
  (is (rc/terminal? {:run/state :failed}))
  (is (not (rc/terminal? {:run/state :running})))
  (is (not (rc/terminal? {:run/state :queued}))))
