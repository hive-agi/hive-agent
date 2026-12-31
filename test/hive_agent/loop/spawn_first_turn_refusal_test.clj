(ns hive-agent.loop.spawn-first-turn-refusal-test
  "A spawn that carries a task and whose first LLM call is refused fails the
   spawn itself with the classified cause, instead of returning a ling id for
   a ling that is already dead. Provider calls go through an injected
   ILLMProvider port; no network."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bb]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.spawn :as spawn]
            [hive-spi.addon.headless :as headless]))

(defn- provider [calls f]
  (reify proto/ILLMProvider
    (chat-completion [_ _] (swap! calls inc) (f))
    (chat-completion-stream [_ _] (throw (ex-info "stream not used" {})))))

(defn- rejecting [calls status message]
  (provider calls #(throw (ex-info message {:status status}))))

(defn- backend-over [llm-provider]
  (adapter/make-agentic-loop-backend
   (fn [id cfg]
     (bb/make-bb-agentic-loop
      (assoc cfg :agent-id id :chat-points? false :stall-ms 0
             :shout-fn (fn [_ _ _] nil)
             :llm-fn (bb-provider/provider->llm-fn
                      llm-provider {:model "kimi-code/k3" :provider :kimi}
                      nil {:agent-id id :max-retries 0}))))
   :test-backend #{}))

(deftest spawn-with-a-refused-first-turn-throws-its-cause
  (doseq [[kind status message type] [["not-found" 404 "model: claude" :not-found]
                                      ["auth" 401 "Kimi token refused" :auth]]]
    (testing kind
      (let [calls (atom 0)
            backend (backend-over (rejecting calls status message))
            ctx {:id (str "refused-" kind) :model "kimi-code/k3" :provider :kimi :cwd "/tmp"}
            thrown (try (headless/headless-spawn! backend ctx {:task "probe" :task-id "t"})
                        nil
                        (catch clojure.lang.ExceptionInfo e e))
            data (ex-data thrown)]
        (is (some? thrown) "spawn must not return a ling id for a dead ling")
        (is (= 1 @calls))
        (is (= :ling/first-turn-failed (:error data)))
        (is (= type (:error/type data)))
        (is (= status (:status-code data)))
        (is (= :kimi (:provider data)))
        (is (= :test-backend (:backend data)))
        (is (str/includes? (ex-message thrown) message)
            "the message alone names the provider's words")))))

(deftest spawn-without-a-task-is-not-watched
  (let [calls (atom 0)
        backend (backend-over (rejecting calls 404 "never called"))
        ctx {:id "no-task" :model "kimi-code/k3" :provider :kimi :cwd "/tmp"}]
    (is (= "no-task" (headless/headless-spawn! backend ctx {})))
    (is (zero? @calls))))

(deftest grace-zero-turns-the-watch-off
  (let [calls (atom 0)
        backend (backend-over (rejecting calls 404 "route missing"))
        ctx {:id "grace-off" :model "kimi-code/k3" :provider :kimi :cwd "/tmp"}]
    (is (= "grace-off" (headless/headless-spawn! backend ctx {:task "probe"
                                                              :first-turn-grace-ms 0})))))

(deftrifecta first-turn-refusal-projection
  hive-agent.loop.spawn/first-turn-refusal
  {:apply? true
   :golden-path "test/golden/spawn-first-turn-refusal.edn"
   :cases {:not-found ["ling-a" {:error true :error/type :not-found
                                 :error-message "model: claude"
                                 :error-cause {:status 404 :provider :anthropic
                                               :recovery/rail :permanent
                                               :message "model: claude"}}]
           :auth ["ling-b" {:error true :error/type :auth :error-message "Kimi token refused"
                            :error-cause {:status 401 :provider :kimi :recovery/rail :auth
                                          :message "Kimi token refused"}}]
           :alive ["ling-c" {:result "done" :turns 3}]}
   :gen (gen/tuple (gen/elements ["l1" "l2"])
                   (gen/elements [{:error true :error/type :not-found :error-message "route missing"
                                   :error-cause {:status 404 :provider :kimi :message "route missing"}}
                                  {:error true :error/type :auth :error-message "token refused"
                                   :error-cause {:status 401 :provider :kimi :message "token refused"}}]))
   :pred (fn [{:keys [message data]}]
           (and (= :ling/first-turn-failed (:error data))
                (= :kimi (:provider data))
                (integer? (:status-code data))
                (keyword? (:error/type data))
                (string? message)
                (str/includes? message (get-in data [:reason :message]))))
   :mutations [["drop refusal" (fn [_ _] nil)]
               ["lose the provider's words"
                (fn [ling-id result]
                  {:message (str "Ling " ling-id " failed")
                   :data {:error :ling/first-turn-failed :provider :kimi :status-code 404
                          :error/type (:error/type result)
                          :reason {:message "route missing"}}})]]})
