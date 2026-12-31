(ns hive-agent.runtime.native-control-owner-test
  "Agent ownership in the native run-control: an agent id is held only by a
   non-terminal run (`native/live-owner`), so a terminal run, a cleaned-up run
   or a start that threw never blocks the next submit or continue."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.native-control-test :as fixture]
            [hive-agent.runtime.checkpoint :as checkpoint]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.ports.run-control :as run]))

;; =============================================================================
;; live-owner: pure trifecta
;; =============================================================================

(defn- entry
  "A runs-snapshot entry for AGENT-ID in STATE."
  [agent-id state]
  {:handle {:run/id (str "run-" agent-id) :run/adapter :stub
            :run/transcript-ref {:agent-id agent-id :cursor {:turn 0}}}
   :status {:run/state state :run/cursor {:turn 0}}})

(def ^:private original-live-owner
  "The real live-owner, captured before any mutant replaces the var."
  native/live-owner)

(defn- never-release
  "Pre-fix ownership: any run ever started holds the agent, terminal or not."
  [runs agent-id]
  (some (fn [[id {:keys [handle]}]]
          (when (= agent-id (get-in handle [:run/transcript-ref :agent-id])) id))
        runs))

(defn- release-while-running
  "Ownership that never holds: a live run could be doubled."
  [_runs _agent-id]
  nil)

(def gen-agent (gen/elements ["a" "b" "c"]))

(def gen-runs
  "Snapshots of up to six runs over three agents in every RunState."
  (gen/fmap (fn [rows] (into {} (map-indexed (fn [i [a s]] [(str "r" i) (entry a s)])) rows))
            (gen/vector (gen/tuple gen-agent
                                   (gen/elements [:queued :running :succeeded :failed :cancelled]))
                        0 6)))

(deftrifecta live-owner-contract
  hive-agent.runtime.native-control/live-owner
  {:golden-path "test/golden/runtime/live-owner.edn"
   :apply?      true
   :cases       {:empty                [{} "a"]
                 :queued-same          [{"r1" (entry "a" :queued)} "a"]
                 :running-same         [{"r1" (entry "a" :running)} "a"]
                 :succeeded-same       [{"r1" (entry "a" :succeeded)} "a"]
                 :failed-same          [{"r1" (entry "a" :failed)} "a"]
                 :cancelled-same       [{"r1" (entry "a" :cancelled)} "a"]
                 :running-other-agent  [{"r1" (entry "b" :running)} "a"]
                 :terminal-then-live   [{"r1" (entry "a" :succeeded) "r2" (entry "a" :running)} "a"]}
   :gen         (gen/tuple gen-runs gen-agent)
   :pred        #(or (nil? %) (string? %))
   :num-tests   300
   :mutations   [["never-release" never-release]
                 ["release-while-running" release-while-running]]})

(defspec owner-iff-a-non-terminal-run-names-the-agent 300
  (prop/for-all [runs gen-runs agent-id gen-agent]
    (let [owner (original-live-owner runs agent-id)
          live  (set (keep (fn [[id {:keys [handle status]}]]
                             (when (and (= agent-id (get-in handle [:run/transcript-ref :agent-id]))
                                        (not (run/terminal? status)))
                               id))
                           runs))]
      (if (seq live) (contains? live owner) (nil? owner)))))

;; =============================================================================
;; start-owned! through stub ports
;; =============================================================================

(defn- store-factory
  "A transcript store per open that closes at once."
  [_]
  {:ok (fixture/->StoreStub (atom []) (atom false) (promise) (doto (promise) (deliver true)) false)})

(defrecord GatedDriver [gate calls]
  worker/INativeExecution
  (execute! [_ id _ emit! _]
    (swap! calls conj id)
    @gate
    (emit! {:role :assistant :content "done"})
    {:state :succeeded})
  worker/INativeSessionExecution
  (execute-session! [_ id _ session emit! _]
    (swap! calls conj id)
    @gate
    (emit! {:role :assistant :content "done"})
    {:state :succeeded :native-session (or session "native-1")}))

(defrecord RefusingModelDriver [calls]
  worker/INativeExecution
  (execute! [_ id _ _ _] (swap! calls conj id) {:state :succeeded})
  worker/IModelSelection
  (select-model [_ model]
    (throw (ex-info "Driver refuses this model." {:model model}))))

(defrecord MemoryCheckpoint [saved claims]
  checkpoint/IRunCheckpoint
  (save! [_ agent-id completion] (swap! saved assoc agent-id completion) {:ok nil})
  (read-completion [_ agent-id]
    (if-let [c (get @saved agent-id)] {:ok c} {:error :run/not-found}))
  checkpoint/IRunSuccessor
  (claim-successor! [_ parent _child]
    (let [id (:run/id parent)]
      (if (contains? @claims id)
        {:error :run/already-claimed}
        (do (swap! claims conj id)
            {:ok (get-in @saved [(get-in parent [:run/transcript-ref :agent-id]) :native-session])})))))

(def spec {:run/adapter :stub :run/agent-id "owner" :run/task "hello"})

(deftest a-start-that-throws-does-not-hold-the-agent
  (let [calls   (atom [])
        control (native/control :stub (->RefusingModelDriver calls) store-factory)]
    (is (thrown? clojure.lang.ExceptionInfo
                 (run/submit! control (assoc spec :run/opts {:model "m1"}))))
    (let [handle (:ok (run/submit! control spec))]
      (is (map? handle) "the same agent id is admitted after the throwing start")
      (is (= :succeeded (get-in (run/await-run control handle 1000) [:ok :run/state]))))))

(deftest a-live-run-holds-the-agent-until-it-is-terminal
  (let [gate    (promise)
        control (native/control :stub (->GatedDriver gate (atom [])) store-factory)
        first-h (:ok (run/submit! control spec))]
    (try
      (testing "while the first run is live the id is owned"
        (is (= :run/agent-already-owned (:error (run/submit! control spec)))))
      (deliver gate true)
      (is (= :succeeded (get-in (run/await-run control first-h 1000) [:ok :run/state])))
      (testing "after it is terminal the id is free, without cleanup"
        (let [second-h (:ok (run/submit! control spec))]
          (is (map? second-h))
          (is (not= (:run/id first-h) (:run/id second-h)))
          (is (= :succeeded (get-in (run/await-run control second-h 1000) [:ok :run/state])))))
      (finally (deliver gate true)))))

(deftest continue-under-the-same-agent-after-a-terminal-run-is-admitted
  (let [gate    (doto (promise) (deliver true))
        calls   (atom [])
        control (native/control :stub (->GatedDriver gate calls) store-factory
                                (->MemoryCheckpoint (atom {}) (atom #{})))
        parent  (:ok (run/submit! control spec))]
    (is (= :succeeded (get-in (run/await-run control parent 1000) [:ok :run/state])))
    (let [child (:ok (run/continue! control parent (assoc spec :run/task "next")))]
      (is (map? child) "the second dispatch to a subscription ling is not refused")
      (is (= :succeeded (get-in (run/await-run control child 1000) [:ok :run/state])))
      (is (= 2 (count @calls))))))
