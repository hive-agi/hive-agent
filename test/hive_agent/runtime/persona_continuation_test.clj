(ns hive-agent.runtime.persona-continuation-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.checkpoint :as checkpoint]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.native-control-test :as fixture]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.ports.run-control :as run]
            [hive-agent.catchup.persona-lens :as persona])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn- completion [control handle]
  ;; The worker delivers :done after it closes the transcript and saves the
  ;; checkpoint. A driver-return signal alone would be too early.
  @(-> (native/owned (:runs control) handle) :done))

(deftest durable-persona-restores-before-native-successor-executes
  (let [attrs (into-array FileAttribute [(PosixFilePermissions/asFileAttribute
                                         (PosixFilePermissions/fromString "rwx------"))])
        root (Files/createTempDirectory "hive-persona-continuation-" attrs)
        seen (atom [])
        driver (reify
                 worker/INativeExecution
                 (execute! [_ _ _ _ _] (throw (ex-info "Native session required" {})))
                 worker/INativeSessionExecution
                 (execute-session! [_ id _ session _ _]
                   (swap! seen conj {:id id :lens (persona/provider id "project") :session session})
                   {:state :succeeded :native-session (or session "native-session-1")}))
        stores (fn [id]
                 (Files/createDirectory (.resolve root id) attrs)
                 (let [release (promise)]
                   (deliver release true)
                   {:ok (fixture/->StoreStub (atom []) (atom false) (promise) release false)}))
        lens {:priority-tags ["session-control"] :caps {:decisions 20 :snippets 0}}
        normalized (update lens :priority-tags set)
        parent-id (str "persona-parent-" (java.util.UUID/randomUUID))
        child-id (str "persona-child-" (java.util.UUID/randomUUID))]
    (try
      (let [first-control (native/control :stub driver stores (checkpoint/->FileCheckpoint root))
            spec {:run/adapter :stub :run/agent-id parent-id :run/task "inspect"
                  :run/opts {:persona lens}}
            parent (:ok (run/submit! first-control spec))]
        (is (= :succeeded (get-in (completion first-control parent) [:ok :run/state])))
        (is (= normalized
               (get-in (checkpoint/read-completion (checkpoint/->FileCheckpoint root) parent-id)
                       [:ok :persona])))
        ;; Simulate loss of process-local persona state and reconstruct the control
        ;; plus checkpoint adapter; only files survive this boundary.
        (persona/unregister-persona-lens! parent-id)
        (persona/unregister-persona-lens! (:run/id parent))
        (let [fresh-control (native/control :stub driver stores (checkpoint/->FileCheckpoint root))
              child (:ok (run/continue! fresh-control parent
                          {:run/adapter :stub :run/agent-id child-id :run/task "implement"}))]
          (is (= :succeeded (get-in (completion fresh-control child) [:ok :run/state])))
          (is (= [{:id (:run/id parent) :lens normalized :session nil}
                  {:id (:run/id child) :lens normalized :session "native-session-1"}] @seen))
          (is (= {:caps (:caps lens)} (persona/bundle-profile child-id "project")))
          (is (= normalized
                 (get-in (checkpoint/read-completion (checkpoint/->FileCheckpoint root) child-id)
                         [:ok :persona])))))
      (finally
        (doseq [id [parent-id child-id]]
          (persona/unregister-persona-lens! id)
          (let [p (.resolve root id)]
            (doseq [filename ["completion.edn" "successor.edn"]]
              (Files/deleteIfExists (.resolve p filename)))
            (Files/deleteIfExists p)))
        (doseq [entry @seen] (persona/unregister-persona-lens! (:id entry)))
        (Files/deleteIfExists root)))))

(deftest persona-requires-checkpoint-and-rejects-unrelated-run-options
  (let [calls (atom 0)
        control (native/control :stub (fixture/->DriverStub (fn [& _] (swap! calls inc)))
                                 (fn [_] (swap! calls inc) {:error :unused}))
        spec {:run/adapter :stub :run/agent-id "persona-reject" :run/task "task"}]
    (is (= :run/unsupported-spec
           (:error (run/submit! control (assoc spec :run/opts {:persona {:caps {:decisions 0}}})))))
    (is (= :run/unsupported-spec
           (:error (run/submit! control (assoc spec :run/opts {:cwd "/tmp"})))))
    (is (zero? @calls))))
