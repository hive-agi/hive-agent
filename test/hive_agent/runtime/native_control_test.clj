(ns hive-agent.runtime.native-control-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.ports.run-control :as run]
            [hive-agent.loop.transcript.store :as store]
            [hive-agent.loop.events.bridge :as loop-events]))

(defrecord StoreStub [entries closed close-enter close-release fail-close]
  store/ITranscriptStore
  (append-entry! [_ entry]
    (if @closed {:error :closed} (do (swap! entries conj entry) {:ok entry})))
  (transcript-since [_ cursor]
    {:ok (filterv #(> (:transcript/turn %) (:turn cursor)) @entries)})
  (query-by-agent [_ id] {:ok (filterv #(= id (:transcript/agent-id %)) @entries)})
  (query-by-time-range [_ _ _] {:ok @entries})
  (fork-from-cursor [_ _] {:error :not-supported})
  (close! [_]
    (deliver close-enter true)
    @close-release
    (if fail-close {:error :disk-failure} (do (reset! closed true) {:ok {:closed? true}}))))

(defrecord DriverStub [run-fn]
  worker/INativeExecution
  (execute! [_ id task emit! cancelled?] (run-fn id task emit! cancelled?)))

(defn setup [run-fn fail-close]
  (let [entries (atom []) closed (atom false) enter (promise) release (promise)
        sink (->StoreStub entries closed enter release fail-close)
        control (native/control :stub (->DriverStub run-fn) (fn [_] {:ok sink}))]
    {:control control :sink sink :entries entries :closed closed :enter enter :release release}))

(def spec {:run/adapter :stub :run/agent-id "owned" :run/task "hello"})

(deftest native-outcomes-publish-host-slave-status
  (doseq [[outcome expected] [[:failed :error]
                              [:succeeded :idle]
                              [:cancelled :killed]]]
    (let [published (atom [])
          {:keys [control release]}
          (setup (fn [& _] {:state outcome}) false)
          agent-id (str "status-" (name outcome))]
      (with-redefs [loop-events/headless-status-changed!
                    (fn [payload] (swap! published conj payload))]
        (try
          (let [handle (:ok (run/submit! control (assoc spec :run/agent-id agent-id)))]
            (deliver release true)
            (is (= outcome (get-in (run/await-run control handle 1000)
                                   [:ok :run/state])))
            (is (not= ::timeout (deref (:worker (native/owned (:runs control) handle))
                                        1000 ::timeout)))
            (is (= [(cond-> {:agent-id agent-id :status expected :backend :hive-agent}
                      (= :failed outcome) (assoc :error/type :worker/provider-failed
                                                 :message ":worker/provider-failed"))]
                   @published)))
          (finally (deliver release true)))))))

(deftest shutdown-stops-admission-before-waiting-for-workers
  (let [started (promise) proceed (promise)
        {:keys [control release]}
        (setup (fn [_ _ _ cancelled?]
                 (deliver started true) @proceed
                 {:state (if (cancelled?) :cancelled :succeeded)}) false)
        handle (:ok (run/submit! control spec))]
    (try
      (is (true? (deref started 1000 false)))
      (is (= :run/drain-timeout (:error (native/stop-all! control 0))))
      (is (= :run/stopped (:error (run/submit! control (assoc spec :run/agent-id "new-agent")))))
      (deliver release true)
      (deliver proceed true)
      (is (= {:ok nil} (native/stop-all! control 1000)))
      (is (= :cancelled (get-in (run/await-run control handle 0) [:ok :run/state])))
      (finally (deliver release true) (deliver proceed true)))))

(deftest late-producer-and-cleanup-cannot-reopen-transcript
  (let [emit (promise)
        {:keys [control release entries]}
        (setup (fn [_ _ emit! _] (deliver emit emit!) {:state :succeeded}) false)
        handle (:ok (run/submit! control spec))]
    (deliver release true)
    (is (= :succeeded (get-in (run/await-run control handle 1000) [:ok :run/state])))
    (is (thrown? clojure.lang.ExceptionInfo
                 ((deref emit 1000 nil) {:role :assistant :content "too late"})))
    (is (= ["hello"] (mapv :transcript/content @entries)))
    (is (= {:ok nil} (run/cleanup! control handle)))
    (let [next-handle (:ok (run/submit! control spec))]
      (is (map? next-handle) "a terminal, cleaned-up run no longer owns its agent id")
      (is (not= (:run/id handle) (:run/id next-handle)))
      (is (run/terminal? (:ok (run/await-run control next-handle 1000)))))
    (is (= ["hello"] (mapv :transcript/content @entries))
        "the closed transcript of the first run was not reopened")
    (is (= {:ok nil} (run/cleanup! control handle)))))

(deftest missing-transcript-does-not-certify-empty-completion
  (let [calls (atom 0)
        control (native/control :stub (->DriverStub (fn [& _] (swap! calls inc)))
                               (fn [_] {:error :disk-unavailable}))
        handle (:ok (run/submit! control spec))]
    (is (= :worker/close-failed (:error (run/await-run control handle 1000))))
    (is (not (run/terminal? (:ok (run/observe-run control handle)))))
    (is (zero? @calls))))

(deftest terminal-publishes-only-after-close-and-refuses-late-events
  (let [{:keys [control sink entries closed enter release]}
        (setup (fn [_ _ emit! _] (emit! {:role :assistant :content "answer"})
                 {:state :succeeded}) false)
        handle (:ok (run/submit! control spec))]
    (try
      (is (true? (deref enter 1000 false)))
      (is (= :running (get-in (run/observe-run control handle) [:ok :run/state])))
      (is (= :run/timeout (:error (run/await-run control handle 0))))
      (is (= :run/not-terminal (:error (run/cleanup! control handle))))
      (is (not @closed))
      (deliver release true)
      (let [out (:ok (run/await-run control handle 1000))]
        (is (run/valid-run-outcome? out))
        (is (= :succeeded (:run/state out)))
        (is @closed)
        (is (= {:ok []} (store/transcript-since sink (:run/final-cursor out))))
        (is (= ["hello" "answer"] (mapv :transcript/content @entries))))
      (finally (deliver release true)))))

(deftest cancellation-is-request-until-driver-stops-and-store-closes
  (let [started (promise) driver-release (promise)
        {:keys [control enter release closed]}
        (setup (fn [_ _ _ cancelled?] (deliver started true) @driver-release
                 {:state (if (cancelled?) :cancelled :succeeded)}) false)
        handle (:ok (run/submit! control spec))]
    (try
      (is (true? (deref started 1000 false)))
      (is (= :running (get-in (run/cancel! control handle) [:ok :run/state])))
      (is (not @closed))
      (deliver driver-release true)
      (is (true? (deref enter 1000 false)))
      (is (= :run/timeout (:error (run/await-run control handle 0))))
      (deliver release true)
      (is (= :cancelled (get-in (run/await-run control handle 1000) [:ok :run/state])))
      (finally (deliver driver-release true) (deliver release true)))))

(deftest close-failure-cannot-certify-terminal
  (let [{:keys [control release]} (setup (fn [& _] {:state :succeeded}) true)
        handle (:ok (run/submit! control spec))]
    (deliver release true)
    (is (= :worker/close-failed (:error (run/await-run control handle 1000))))
    (is (not (run/terminal? (:ok (run/observe-run control handle)))))
    (is (= :run/not-terminal (:error (run/cleanup! control handle))))))

(deftest coordinates-and-unsupported-resume-have-no-hidden-effects
  (let [calls (atom 0)
        control (native/control :stub (->DriverStub (fn [& _] (swap! calls inc)))
                               (fn [_] (swap! calls inc) {:error :unused}))]
    (is (= :run/unsupported-spec (:error (run/submit! control (assoc spec :run/resume-from {:turn 1})))))
    (is (= :run/unsupported-spec (:error (run/submit! control (assoc spec :run/agent-id "../escape")))))
    (is (= :run/not-found (:error (run/observe-run control {:run/id "foreign"}))))
    (is (zero? @calls))))
