(ns hive-agent.runtime.successor-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.checkpoint :as checkpoint]
            [hive-agent.runtime.composed :as composed]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.native-control-test :as fixture]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.ports.run-control :as run])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defrecord Driver [calls]
  worker/INativeExecution
  (execute! [_ _ _ _ _] (throw (ex-info "Unexpected legacy dispatch" {})))
  worker/INativeSessionExecution
  (execute-session! [_ id _ session emit! _]
    (swap! calls conj [id session])
    (emit! {:role :assistant :content "continued"})
    {:state :succeeded :native-session session}))

(deftest competing-controllers-have-one-successor-and-restart-does-not-replay
  (let [attrs (into-array FileAttribute [(PosixFilePermissions/asFileAttribute
                                        (PosixFilePermissions/fromString "rwx------"))])
        root (Files/createTempDirectory "hive-successor-test-" attrs)
        _ (Files/createDirectory (.resolve root "parent") attrs)
        parent {:run/id "parent-run" :run/adapter :kimi
                :run/transcript-ref {:agent-id "parent" :cursor {:turn 0}}}
        cp (checkpoint/->FileCheckpoint root)
        completion {:handle parent :native-session "owned-native"
                    :status {:run/state :succeeded :run/cursor {:turn 2} :run/final-cursor {:turn 2}}}
        calls (atom [])
        factory (fn [id]
                  (Files/createDirectory (.resolve root id) attrs)
                  {:ok (fixture/->StoreStub (atom []) (atom false) (promise)
                                           (doto (promise) (deliver true)) false)})
        make-control #(native/control :kimi (->Driver calls) factory (checkpoint/->FileCheckpoint root))
        a (make-control) b (make-control) gate (promise)]
    (try
      (is (= {:ok nil} (checkpoint/save! cp "parent" completion)))
      (let [jobs (mapv (fn [[control id]]
                         (future @gate [control (run/continue! control parent
                                                  {:run/adapter :kimi :run/agent-id id :run/task "next"})]))
                       [[a "child-a"] [b "child-b"]])]
        (deliver gate true)
        (let [results (mapv #(deref % 3000 ::timeout) jobs)
              winners (filter #(get-in % [1 :ok]) results)
              [control reply] (first winners)
              child (:ok reply)]
          (is (= 1 (count winners)))
          (is (= :succeeded (get-in (run/await-run control child 3000) [:ok :run/state])))
          (is (= 1 (count @calls)))
          (is (= "owned-native" (second (first @calls))))
          (is (= {:ok completion} (checkpoint/read-completion cp "parent")))
          (is (:error (run/continue! (make-control) parent
                         {:run/adapter :kimi :run/agent-id "retry" :run/task "next"})))
          (is (= 1 (count @calls)))
          (let [extensions (composed/extensions {:agent/run-adapters {:kimi (make-control)}})
                next (:ok ((:ag/run-continue extensions)
                            {:parent child :spec {:run/adapter :kimi :run/agent-id "grandchild" :run/task "next"}}))]
            (is (map? next))
            (is (= :succeeded (get-in (run/await-run ((:ag/run-control extensions)) next 3000)
                                     [:ok :run/state])))
            (is (= 2 (count @calls)))) ))
      (finally
        (deliver gate true)
        (doseq [file (reverse (file-seq (.toFile root)))] (.delete file))))))

(deftest invalid-parent-cannot-become-a-new-submission
  (let [calls (atom [])
        control (native/control :kimi (->Driver calls) (fn [_] (throw (ex-info "No effect" {}))))]
    (is (= :run/invalid-coordinate
           (:error (run/continue! control nil {:run/adapter :kimi :run/agent-id "new" :run/task "task"}))))
    (is (empty? @calls))))
