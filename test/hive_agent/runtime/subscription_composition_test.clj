(ns hive-agent.runtime.subscription-composition-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.composed :as composed]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.native-control-test :as stores]
            [hive-agent.runtime.rpc-driver-test :as rpc-fixture]
            [hive-agent.runtime.claude-driver-test :as claude-fixture]
            [hive-agent.runtime.claude-driver :as claude]
            [hive-agent.runtime.kimi-driver :as kimi]
            [hive-agent.runtime.codex-driver :as codex]
            [hive-agent.runtime.event-stream :as stream]
            [hive-agent.runtime.lifetime :as lifetime]
            [hive-agent.ports.run-control :as run]
            [hive-agent.loop.transcript.store :as store]))

(defrecord ClaudeSessionFactory []
  claude/IClaudeSessionFactory
  (open-session! [_ id callbacks]
    (let [exited (promise)]
      (deliver exited true)
      (claude-fixture/->SessionStub
        callbacks
        [{:type "assistant" :session_id id
          :message {:content [{:type "text" :text "answer"}]}}
         {:type "result" :session_id id :is_error false}]
        (promise) exited (atom [])))))

(deftest provider-workers-compose-through-addon-extensions
  (let [sinks (atom {})
        make-store (fn [id]
                     (let [release (promise)
                           sink (stores/->StoreStub (atom []) (atom false)
                                                   (promise) release false)]
                       (deliver release true)
                       (swap! sinks assoc id sink)
                       {:ok sink}))
        rpc-driver (fn [factory script]
                     (let [{:keys [exited] :as ports} (rpc-fixture/fixture script)]
                       (deliver exited true)
                       (factory (:factory ports))))
        adapters {:kimi (native/control :kimi (rpc-driver kimi/driver rpc-fixture/kimi-script) make-store)
                  :codex (native/control :codex (rpc-driver codex/driver rpc-fixture/codex-script) make-store)
                  :claude (native/control :claude (claude/driver (->ClaudeSessionFactory)) make-store)}
        extensions (composed/extensions {:agent/run-adapters adapters})
        router ((:ag/run-control extensions))]
    (is (= #{:kimi :codex :claude} (set (map :adapter ((:ag/run-catalog extensions))))))
    (doseq [adapter [:kimi :codex :claude]]
      (let [id (str "owned-" (name adapter))
            handle (:ok (run/submit! router {:run/adapter adapter :run/agent-id id :run/task "hello"}))
            outcome (:ok (run/await-run router handle 2000))
            sink (get @sinks id)]
        (is (run/valid-run-handle? handle))
        (is (= :succeeded (:run/state outcome)))
        (is (run/valid-run-outcome? outcome))
        (is (= ["hello" "answer"]
               (mapv :transcript/content (:ok (store/query-by-agent sink id)))))
        (is (= {:ok []} (store/transcript-since sink (:run/final-cursor outcome))))
        (is (= {:ok nil} (run/cleanup! router handle)))))))
