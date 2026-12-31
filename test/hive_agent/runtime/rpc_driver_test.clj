(ns hive-agent.runtime.rpc-driver-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.rpc-driver :as driver]
            [hive-agent.runtime.kimi-driver :as kimi]
            [hive-agent.runtime.codex-driver :as codex]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.lifetime :as lifetime]
            [hive-agent.runtime.worker :as worker]
            [clojure.string :as str]
            [hive-agent.loop.transcript.store :as store]))

(defrecord RpcStub [calls replies script callbacks closed exited]
  rpc/IJsonRpc
  (send-request! [_ method params]
    (let [id (inc (count @replies))]
      (swap! calls conj [:send method params])
      (swap! replies assoc id (script method params callbacks))
      {:ok id}))
  (await-response [_ id _]
    (swap! calls conj [:await id])
    (let [reply (first (get @replies id))]
      (swap! replies update id #(if (next %) (vec (next %)) %))
      reply))
  (forget-response! [_ id] (swap! calls conj [:forget id]) {:ok nil})
  (notify! [_ method params] (swap! calls conj [:notify method params]) {:ok nil})
  (close! [_] (deliver closed true) {:ok nil})
  lifetime/IProcessExit
  (await-exit! [_ timeout-ms] (deref exited timeout-ms false)))

(defrecord FactoryStub [calls script closed exited]
  driver/IRpcRuntimeFactory
  (open-runtime! [_ callbacks]
    (->RpcStub calls (atom {}) script callbacks closed exited)))

(defn fixture [script]
  (let [calls (atom []) closed (promise) exited (promise)]
    {:calls calls :closed closed :exited exited
     :factory (->FactoryStub calls script closed exited)}))

(defn kimi-script [method _ callbacks]
  (case method
    "session/new" [{:ok {:sessionId "owned"}}]
    "session/prompt"
    (do ((:on-notification callbacks)
         {:method "session/update" :params {:sessionId "foreign"
           :update {:sessionUpdate "agent_message_chunk" :content {:type "text" :text "hidden"}}}})
        ((:on-notification callbacks)
         {:method "session/update" :params {:sessionId "owned"
           :update {:sessionUpdate "agent_message_chunk" :content {:type "text" :text "answer"}}}})
        [{:error :rpc/timeout} {:ok {:stopReason "end_turn"}}])
    [{:ok {}}]))

(deftest kimi-timeout-polls-same-prompt-and-waits-for-exit
  (let [{:keys [calls closed exited factory]} (fixture kimi-script)
        output (atom [])
        job (future (worker/execute! (kimi/driver factory) "run" "hello"
                       #(swap! output conj %) (constantly false)))]
    (try
      (is (true? (deref closed 1000 false)))
      (is (= ::pending (deref job 0 ::pending)))
      (deliver exited true)
      (is (= {:state :succeeded} (deref job 1000 ::timeout)))
      (is (= [{:role :assistant :content "answer"}] @output))
      (is (= 1 (count (filter #(= [:send "session/prompt"] (vec (take 2 %))) @calls))))
      (is (= 2 (count (filter #(= [:await 4] %) @calls))))
      (finally (deliver exited true)))))

(defn codex-script [method _ callbacks]
  (case method
    "account/read" [{:ok {:account {:type "chatgpt"}}}]
    "thread/start" [{:ok {:thread {:id "thread"}}}]
    "turn/start"
    (do
      ((:on-notification callbacks) {:method "item/agentMessage/delta"
                                    :params {:threadId "foreign" :turnId "turn" :delta "hidden"}})
      ((:on-notification callbacks) {:method "item/agentMessage/delta"
                                    :params {:threadId "thread" :turnId "turn" :delta "answer"}})
      ((:on-notification callbacks) {:method "turn/completed"
                                    :params {:threadId "thread" :turn {:id "turn" :status "completed"}}})
      [{:ok {:turn {:id "turn" :status "inProgress"}}}])
    [{:ok {}}]))

(deftest eof-after-buffered-completion-preserves-completion
  (let [{:keys [exited factory]}
        (fixture (fn [method params callbacks]
                   (let [reply (codex-script method params callbacks)]
                     (when (= method "turn/start") ((:on-disconnect callbacks) {}))
                     reply)))]
    (deliver exited true)
    (is (= {:state :succeeded}
           (worker/execute! (codex/driver factory) "run" "hello" identity (constantly false))))))

(deftest codex-start-ack-is-not-completion
  (let [started (promise) cancel (atom false)
        {:keys [closed exited factory]}
        (fixture (fn [method params callbacks]
                   (if (= method "turn/start")
                     (do (deliver started true) [{:ok {:turn {:id "turn" :status "inProgress"}}}])
                     (codex-script method params callbacks))))
        job (future (worker/execute! (codex/driver factory) "run" "hello" identity #(deref cancel)))]
    (try
      (is (true? (deref started 1000 false)))
      (is (= ::pending (deref job 0 ::pending)))
      (reset! cancel true)
      (is (true? (deref closed 1000 false)))
      (deliver exited true)
      (is (= {:state :cancelled} (deref job 1000 ::timeout)))
      (finally (reset! cancel true) (deliver exited true)))))

(deftest early-output-overflow-fails-without-replay
  (let [{:keys [closed exited calls factory]}
        (fixture (fn [method params callbacks]
                   (if (= method "turn/start")
                     (do ((:on-notification callbacks)
                          {:method "item/agentMessage/delta"
                           :params {:threadId "thread" :turnId "turn"
                                    :delta (apply str (repeat 1048577 "x"))}})
                         [{:ok {:turn {:id "turn"}}}])
                     (codex-script method params callbacks))))]
    (deliver exited true)
    (is (= :failed (:state (worker/execute! (codex/driver factory) "run" "hello" identity (constantly false)))))
    (is (= 1 (count (filter #(= [:send "turn/start"] (vec (take 2 %))) @calls))))
    (is (true? (deref closed 1000 false)))))

(deftest codex-early-events-are-reconciled-against-acknowledged-turn
  (let [{:keys [calls closed exited factory]} (fixture codex-script)
        output (atom [])]
    (deliver exited true)
    (is (= {:state :succeeded}
           (worker/execute! (codex/driver factory) "run" "hello"
                            #(swap! output conj %) (constantly false))))
    (is (= [{:role :assistant :content "answer"}] @output))
    (is (true? (deref closed 1000 false)))
    (is (= 1 (count (filter #(= [:send "turn/start"] (vec (take 2 %))) @calls))))))

(deftest codex-refuses-api-account-before-prompt
  (let [{:keys [calls closed exited factory]}
        (fixture (fn [method params callbacks]
                   (if (= method "account/read")
                     [{:ok {:account {:type "apiKey"}}}]
                     (codex-script method params callbacks))))]
    (deliver exited true)
    (is (= :failed (:state (worker/execute! (codex/driver factory) "run" "hello" identity (constantly false)))))
    (is (not-any? #(= [:send "turn/start"] (vec (take 2 %))) @calls))
    (is (true? (deref closed 1000 false)))))

(deftest cancellation-does-not-replay-pending-rpc
  (let [{:keys [calls closed exited factory]} (fixture (fn [& _] [{:error :rpc/timeout}]))]
    (deliver exited true)
    (is (= {:state :cancelled}
           (worker/execute! (kimi/driver factory) "run" "hello" identity (constantly true))))
    (is (= 1 (count (filter #(= :send (first %)) @calls))))
    (is (true? (deref closed 1000 false)))))

(deftest failed-rpc-preserves-redacted-cause-in-completion-and-status
  (let [secret "sk-testSuperSecret123456789"
        {:keys [factory exited]}
        (fixture (fn [_ _ _]
                   (throw (ex-info (str "Missing bwrap bind /tmp/hive-workspace token=" secret)
                                   {:error :driver/missing-bwrap-bind}))))
        _ (deliver exited true)
        outcome (worker/execute! (kimi/driver factory) "run" "hello" identity (constantly false))]
    (is (= :failed (:state outcome)))
    (is (= :driver/missing-bwrap-bind (:error outcome)))
    (is (str/includes? (:message outcome) "Missing bwrap bind"))
    (is (not (str/includes? (:message outcome) secret)))
    (is (str/includes? (:message outcome) "[REDACTED]"))
    (let [closed (promise)
          store (reify hive-agent.loop.transcript.store/ITranscriptStore
                  (append-entry! [_ _] {:ok nil})
                  (transcript-since [_ _] {:ok []})
                  (query-by-agent [_ _] {:ok []})
                  (query-by-time-range [_ _ _] {:ok []})
                  (fork-from-cursor [_ _] {:ok nil})
                  (close! [_] (deliver closed true) {:ok nil}))
          completion (promise)
          job (worker/start! (kimi/driver factory) (fn [_] {:ok store})
                             "run" "agent" "hello"
                             {:completion! (fn [final result]
                                             (deliver completion [final result]) {:ok nil})})
          [final result] (deref completion 2000 ::timeout)]
      (is (true? (deref closed 2000 false)))
      (is (= outcome result))
      (is (= {:error/type :driver/missing-bwrap-bind :error/message (:message outcome)}
             (:run/error final)))
      (is (= (:run/error final) (:run/error @(:status job)))))))

(deftest rpc-failure-cancellation-and-untrusted-data
  (is (= {:state :cancelled}
         (driver/failure (ex-info "token=private" {:error :driver/cancelled}))))
  (let [out (driver/failure (ex-info "authorization: Bearer abc123456789 token=abc123456789"
                                     {:error :driver/token-abc123456789}))]
    (is (= :driver/execution-failed (:error out)))
    (is (not (str/includes? (:message out) "abc123456789"))))
  (let [out (driver/failure (ex-info "Missing bwrap bind" {:error :driver/response-failed}))]
    (is (= :driver/response-failed (:error out)))
    (is (= "Missing bwrap bind" (:message out))))
  (when-let [home (System/getenv "HOME")]
    (when (>= (count home) 8)
      (let [out (driver/failure (ex-info (str "Unexpected path " home)
                                         {:error :driver/response-failed}))]
        (is (not (str/includes? (:message out) home)))))))

(deftest redaction-covers-multiple-labelled-and-opaque-secrets
  (let [out (driver/failure (ex-info "authorization: Bearer abc123456789; API_KEY=secret_value token=other_value sk-longsecret123456789" {:error :driver/bad-token}))]
    (is (= :driver/execution-failed (:error out)))
    (is (not (str/includes? (:message out) "abc123456789")))
    (is (not (str/includes? (:message out) "secret_value")))
    (is (not (str/includes? (:message out) "other_value")))
    (is (not (str/includes? (:message out) "sk-longsecret123456789")))))
