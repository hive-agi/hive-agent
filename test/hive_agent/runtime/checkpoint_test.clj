(ns hive-agent.runtime.checkpoint-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.checkpoint :as checkpoint]
            [hive-agent.runtime.archive :as archive]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.native-control-test :as fixture]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.ports.run-control :as run])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defrecord SessionDriver []
  worker/INativeExecution
  (execute! [_ _ _ _ _] (throw (ex-info "Legacy path must not discard session" {})))
  worker/INativeSessionExecution
  (execute-session! [_ _ _ session emit! _]
    (emit! {:role :assistant :content "answer"})
    {:state :succeeded :native-session (or session "native-owned")}))

(defrecord CheckpointStub [saved closed enter release fail?]
  checkpoint/IRunCheckpoint
  (save! [_ id value]
    (deliver enter @closed)
    @release
    (if fail? {:error :disk-failure} (do (swap! saved assoc id value) {:ok nil})))
  (read-completion [_ id]
    (if-let [value (get @saved id)] {:ok value} {:error :missing})))

(deftest completion-is-persisted-after-close-before-publication-and-survives-new-control
  (let [closed (atom false) close-release (promise) save-enter (promise) save-release (promise)
        sink (fixture/->StoreStub (atom []) closed (promise) close-release false)
        saved (atom {})
        cp (->CheckpointStub saved closed save-enter save-release false)
        control (native/control :stub (->SessionDriver) (fn [_] {:ok sink}) cp)
        handle (:ok (run/submit! control fixture/spec))]
    (try
      (deliver close-release true)
      (is (true? (deref save-enter 1000 false)))
      (is (= :running (get-in (run/observe-run control handle) [:ok :run/state])))
      (is (= :run/timeout (:error (run/await-run control handle 0))))
      (deliver save-release true)
      (let [out (run/await-run control handle 1000)
            fresh (native/control :stub (->SessionDriver) (fn [_] (throw (ex-info "No execution" {}))) cp)]
        (is (= :succeeded (get-in out [:ok :run/state])))
        (is (= "native-owned" (get-in @saved ["owned" :native-session])))
        (is (= out (run/observe-run fresh handle)))
        (is (= out (run/await-run fresh handle 0)))
        (is (= out (run/cancel! fresh handle)))
        (is (= :run/not-found (:error (run/observe-run fresh (assoc handle :run/id "foreign")))))
        (is (nil? (get-in out [:ok :native-session]))))
      (finally (deliver close-release true) (deliver save-release true)))))

(deftest checkpoint-failure-does-not-certify-terminal
  (let [closed (atom false) release (promise)
        sink (fixture/->StoreStub (atom []) closed (promise) release false)
        cp (->CheckpointStub (atom {}) closed (promise) release true)
        control (native/control :stub (->SessionDriver) (fn [_] {:ok sink}) cp)
        handle (:ok (run/submit! control fixture/spec))]
    (deliver release true)
    (is (= :worker/checkpoint-failed (:error (run/await-run control handle 1000))))
    (is @closed)
    (is (not (run/terminal? (:ok (run/observe-run control handle)))))))

(deftest file-checkpoints-reopen-immutably-and-reject-missing-or-foreign-partitions
  (let [attrs (into-array FileAttribute [(PosixFilePermissions/asFileAttribute
                                         (PosixFilePermissions/fromString "rwx------"))])
        root (Files/createTempDirectory "hive-checkpoint-test-" attrs)
        partition (Files/createDirectory (.resolve root "owned") attrs)
        cp (checkpoint/->FileCheckpoint root)
        value {:handle {:run/id "run-1" :run/adapter :kimi
                        :run/transcript-ref {:agent-id "owned" :cursor {:turn 0}}}
               :status {:run/state :succeeded :run/cursor {:turn 2} :run/final-cursor {:turn 2}}
               :native-session "session-owned"}]
    (try
      (is (= {:ok nil} (checkpoint/save! cp "owned" value)))
      (is (= {:ok value} (checkpoint/read-completion (checkpoint/->FileCheckpoint root) "owned")))
      (is (= {:ok nil} (checkpoint/save! cp "owned" value)))
      (is (= :checkpoint/conflict (:error (checkpoint/save! cp "owned" (assoc value :native-session "different")))))
      (is (= :checkpoint/invalid (:error (checkpoint/save! cp "other" value))))
      (is (= :checkpoint/unavailable (:error (checkpoint/read-completion cp "../owned"))))
      (is (= :checkpoint/unavailable (:error (checkpoint/read-completion cp "missing"))))
      (is (= {:ok value} (checkpoint/read-completion cp "owned")))
      (finally
        (Files/deleteIfExists (.resolve partition "completion.edn"))
        (Files/deleteIfExists partition)
        (Files/deleteIfExists root)))))
