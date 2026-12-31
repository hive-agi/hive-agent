(ns hive-agent.runtime.composed-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.ports.run-control :as run]
            [hive-agent.runtime.composed :as composed]
            [hive-dsl.result :as result]))

(defrecord StubRuntime [id calls reply]
  run/IRunSubmit
  (submit! [_ spec]
    (swap! calls conj [:submit id spec])
    (result/ok {:run/id "native-run"
                :run/adapter id
                :run/transcript-ref {:agent-id (:run/agent-id spec)
                                     :cursor {:turn 0}}}))
  run/IRunObserve
  (observe-run [_ handle]
    (swap! calls conj [:observe id handle])
    reply)
  run/IRunAwait
  (await-run [_ handle timeout-ms]
    (swap! calls conj [:await id handle timeout-ms])
    (result/err :run/timeout)))

(defrecord ThrowingRuntime [calls]
  run/IRunSubmit
  (submit! [_ _]
    (swap! calls inc)
    (throw (ex-info "credential=must-not-escape" {:secret "must-not-escape"}))))

(def spec {:run/adapter :codex :run/agent-id "caller-owned" :run/task "Hello"})
(def status (result/ok {:run/state :running :run/cursor {:turn 2}}))

(deftest composition-preserves-provider-and-transcript-identity
  (let [calls (atom [])
        codex (->StubRuntime :codex calls status)
        claude (->StubRuntime :claude calls status)
        extensions (composed/extensions {:agent/run-adapters {:codex codex :claude claude}})
        router ((:ag/run-control extensions))
        handle (:ok (run/submit! router spec))]
    (is (= "caller-owned" (get-in handle [:run/transcript-ref :agent-id])))
    (is (= :codex (:run/adapter handle)))
    (is (= status (run/observe-run router handle)))
    (is (= :run/timeout (:error (run/await-run router handle 10))))
    (is (= [:submit :observe :await] (mapv first @calls)))
    (is (every? #(= :codex (second %)) @calls))
    (is (= [{:adapter :claude :capabilities [:await :observe :submit]}
            {:adapter :codex :capabilities [:await :observe :submit]}]
           ((:ag/run-catalog extensions))))))

(deftest missing-adapter-or-capability-never-falls-back
  (let [calls (atom [])
        router (composed/compose {:codex (->StubRuntime :codex calls status)})
        handle (:ok (run/submit! router spec))]
    (reset! calls [])
    (is (= :run/adapter-unavailable
           (:error (run/submit! router (assoc spec :run/adapter :kimi)))))
    (is (= :run/adapter-unavailable
           (:error (run/submit! router (dissoc spec :run/adapter)))))
    (is (= :run/capability-unavailable (:error (run/cancel! router handle))))
    (is (= :run/capability-unavailable (:error (run/cleanup! router handle))))
    (is (= :run/invalid-timeout (:error (run/await-run router handle -1))))
    (is (= :run/invalid-coordinate (:error (run/observe-run router {}))))
    (is (empty? @calls))))

(deftest exception-after-submission-is-ambiguous-and-redacted
  (let [calls (atom 0)
        router (composed/compose {:codex (->ThrowingRuntime calls)})
        outcome (run/submit! router spec)]
    (is (= {:error :run/adapter-exception :execution :unknown} outcome))
    (is (= 1 @calls))
    (is (not (.contains (pr-str outcome) "must-not-escape")))))

(deftest composition-is-opt-in-and-protocol-checked
  (is (nil? (composed/extensions {})))
  (is (= [] ((:ag/run-catalog (composed/extensions {:agent/run-adapters {}})))))
  (is (thrown? clojure.lang.ExceptionInfo (composed/compose {:codex {}})))
  (is (thrown? clojure.lang.ExceptionInfo (composed/compose {"codex" {}}))))
