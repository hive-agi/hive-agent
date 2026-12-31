(ns hive-agent.sixth-sense.never-started-cause-test
  "A headless ling that fails to start persists its backend error on the
   slave row (:slave/error-message), and the never-started shout read from
   that row names it. Driven end to end: a real failed spawn, the status
   event it emits, the handler, the DataScript write it asks for, the row,
   the liveness projection and the shout text. No network: the provider is
   an injected ILLMProvider."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-agent.events.builders :as builders]
            [hive-agent.events.dispatch :as events]
            [hive-agent.events.fx :as fx]
            [hive-agent.events.handlers :as handlers]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bb]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-spi.addon.headless :as headless]))

(defn- refusing-provider [message]
  (reify proto/ILLMProvider
    (chat-completion [_ _] (throw (ex-info message {:status 401})))
    (chat-completion-stream [_ _] (throw (ex-info "stream not used" {})))))

(defn- failed-start-status
  "Spawn ling ID with a task against a provider that refuses with MESSAGE,
   and return the :headless/status-changed payload its failure emits. The
   wait is on that state, bounded at 90 s: with the host on the classpath
   the run's exit effects (NATS, hivemind, transcript) take tens of seconds."
  [id message]
  (let [seen     (promise)
        observer [::status id]
        backend  (adapter/make-agentic-loop-backend
                  (fn [ling cfg]
                    (bb/make-bb-agentic-loop
                     (assoc cfg :agent-id ling :chat-points? false :stall-ms 0
                            :shout-fn (fn [_ _ _] nil)
                            :llm-fn (bb-provider/provider->llm-fn
                                     (refusing-provider message)
                                     {:model "kimi-code/k3" :provider :kimi}
                                     nil {:agent-id ling :max-retries 0}))))
                  :test-backend #{})]
    (events/observe! observer
                     (fn [[kind payload]]
                       (when (and (= :headless/status-changed kind)
                                  (= id (:agent-id payload))
                                  (= :error (:status payload)))
                         (deliver seen payload))))
    (try
      (headless/headless-spawn! backend {:id id :model "kimi-code/k3" :provider :kimi :cwd "/tmp"}
                                {:task "probe" :task-id "task" :first-turn-grace-ms 0})
      (let [payload (deref seen 90000 nil)]
        (is (some? payload) (str "error status for " id " within 90 s"))
        payload)
      (finally (events/unobserve! observer)))))

(deftest a-failed-start-names-its-backend-error-in-the-never-started-shout
  (let [id      "never-started-cause"
        payload (failed-start-status id "token refused")
        event   (builders/headless-status-changed payload)
        write   (:datascript/update-slave (@#'handlers/handle-headless-status-changed {} event))
        row     (merge {:slave/id id :slave/parent "coordinator" :slave/cwd "/tmp"
                        :slave/spawned-at 0}
                       (fx/slave-updates write))
        spawn   (liveness/slave->spawn row)
        shout   (liveness/never-started-shout (assoc spawn :state :reported) 300000 300000)]
    (is (= "token refused" (:slave/error-message row))
        "the failure's message is persisted where liveness reads it")
    (is (str/includes? (:message shout) "Backend reported: token refused"))))

(deftest the-slave-write-carries-the-wire-tail-when-a-backend-has-one
  (is (= {:slave/status :error :slave/wire-tail "{\"type\":\"error\"}"}
         (fx/slave-updates {:agent-id "a" :status :error
                            :wire-tail "{\"type\":\"error\"}"}))))
