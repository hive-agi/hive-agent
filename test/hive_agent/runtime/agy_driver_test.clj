(ns hive-agent.runtime.agy-driver-test
  "The Antigravity driver against a stub ACP server through the ports: the
   stub is an IRpcRuntimeFactory whose IJsonRpc validates every frame the
   driver sends against propolis.acp.v1.schema and answers with frames that
   validate too. No with-redefs, no process."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.run-tools.dispatch :as rt-dispatch]
            [hive-agent.run-tools.scope :as rt-scope]
            [hive-agent.runtime.agy :as agy]
            [hive-agent.runtime.agy-driver :as d]
            [hive-agent.runtime.lifetime :as lifetime]
            [hive-agent.runtime.registry :as registry]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.rpc-driver :as rpc-driver]
            [hive-agent.runtime.subscriptions :as subs]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.provider.vendors :as vendors]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [malli.core :as m]
            [propolis.acp.v1.schema :as schema]
            [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.substrate :as substrate]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.native-control-test :as native-test]
            [hive-agent.events.handlers :as handlers]
            [hive-agent.events.core :as events]))

(deftest helium-effort-and-unknown-family-drop-test
  (is (= [:low :medium :high :xhigh] (agy/accepted-levels "gemini-helium")))
  (is (nil? (agy/dropped-level "gemini-helium" :low)))
  (is (= [:low nil] (agy/dropped-level "unknown-model" :low)))
  (is (nil? (agy/dropped-level "unknown-model" nil))))

;; ---------------------------------------------------------------------------
;; Stub ACP server

(def request-schemas
  {"initialize"                schema/InitializeRequest
   "session/new"               schema/NewSessionRequest
   "session/prompt"            schema/PromptRequest
   "session/set_config_option" [:map [:sessionId :string] [:configId :string] [:value :string]]})

(def response-schemas
  {"initialize"     schema/InitializeResponse
   "session/new"    schema/NewSessionResponse
   "session/prompt" schema/PromptResponse})

(defn config-options [model level]
  [{:id "model" :name "Model" :type "select" :currentValue model
    :options [{:value "gemini-4-hydrogen" :name "H"} {:value "gemini-4-neon" :name "N"}]}
   {:id "thought_level" :name "Thinking Level" :type "select" :currentValue level
    :options [{:value "low" :name "Low"} {:value "high" :name "High"}]}])

(defn agy-server
  "A scripted `agy acp`: STATE is an atom the stub records into. OPTS
   :auth-missing? answers session/new -32000; :http-mcp? advertises
   mcpCapabilities {:http true}; :prompt runs (fn [callbacks] reply) during
   session/prompt."
  [state {:keys [auth-missing? http-mcp? prompt]}]
  (fn [method params callbacks]
    (let [reply (case method
                  "initialize" {:ok {:protocolVersion 1
                                     :agentCapabilities (cond-> {:loadSession true
                                                                 :sessionCapabilities {:resume {} :close {}}}
                                                          http-mcp? (assoc :mcpCapabilities {:http true}))
                                     :authMethods [{:id "oauth-personal" :name "Log in with Google"}]}}
                  "session/new" (if auth-missing?
                                  {:error :rpc/remote-error :code -32000}
                                  (do (swap! state assoc :mcp-servers (:mcpServers params))
                                      {:ok {:sessionId "s-1" :configOptions (config-options "gemini-4-neon" "high")}}))
                  "session/resume" (do (swap! state assoc :mcp-servers (:mcpServers params))
                                       {:ok {}})
                  "session/load"   {:ok {}}
                  "session/set_config_option"
                  (do (swap! state assoc (:configId params) (:value params))
                      {:ok {:configOptions (config-options (get @state "model" "gemini-4-neon")
                                                           (get @state "thought_level" "high"))}})
                  "session/prompt" (if prompt
                                     (prompt callbacks)
                                     (do ((:on-notification callbacks)
                                          {:method "session/update"
                                           :params {:sessionId (:sessionId params)
                                                    :update {:sessionUpdate "agent_message_chunk"
                                                             :content {:type "text" :text "ok"}}}})
                                         {:ok {:stopReason "end_turn"}}))
                  {:error :rpc/remote-error :code -32601})]
      (when-let [s (get response-schemas method)]
        (when (and (:ok reply) (not (:invalid-on-purpose? (meta reply))))
          (assert (m/validate s (:ok reply)) (str "stub reply invalid " method))))
      reply)))

(defrecord StubRpc [state calls script callbacks closed]
  rpc/IJsonRpc
  (send-request! [_ method params]
    (swap! calls conj [method params])
    (swap! state update :invalid into
           (when-let [s (get request-schemas method)]
             (when-not (m/validate s params) [method])))
    (let [id (count @calls)]
      (swap! state assoc-in [:replies id] (script method params callbacks))
      {:ok id}))
  (await-response [_ id _] (get-in @state [:replies id]))
  (forget-response! [_ _] {:ok nil})
  (notify! [_ method params] (swap! calls conj [method params]) {:ok nil})
  (close! [_] (reset! closed true) {:ok nil})
  lifetime/IProcessExit
  (await-exit! [_ _] true))

(defrecord StubFactory [state calls script closed]
  rpc-driver/IRpcRuntimeFactory
  (open-runtime! [_ callbacks] (->StubRpc state calls script callbacks closed)))

(defn fixture [opts]
  (let [state (atom {:invalid []}) calls (atom []) closed (atom false)]
    {:state state :calls calls :closed closed
     :factory (->StubFactory state calls (agy-server state opts) closed)}))

(defn update-frame [session update]
  {:method "session/update" :params {:sessionId session :update update}})

(defn turn! [execution task]
  (let [out (atom [])]
    [(worker/execute! execution "run" task #(swap! out conj %) (constantly false)) @out]))

(defn- tool-prompt [permission before-tool chunks]
  (fn [{:keys [on-request on-notification]}]
    (before-tool)
    (let [tool {:toolCallId "read-1" :kind "read" :title "Read VERSION"}
          notify #(on-notification (update-frame "s-1" %))
          text! #(notify {:sessionUpdate "agent_message_chunk" :content {:type "text" :text %}})]
      (text! "I will read it.")
      (notify (assoc tool :sessionUpdate "tool_call" :status "pending"))
      (reset! permission
              (on-request {:method "session/request_permission"
                           :params {:sessionId "s-1" :toolCall tool
                                    :options [{:optionId "allow" :name "Allow once" :kind "allow_once"}
                                              {:optionId "deny" :name "Deny once" :kind "reject_once"}]}}))
      (when (= "allow" (get-in @permission [:result :outcome :optionId]))
        (notify {:sessionUpdate "tool_call_update" :toolCallId "read-1"
                 :status "completed" :rawOutput "1: version-42"})
        (run! text! chunks))
      (on-notification (update-frame "other-session" {:sessionUpdate "agent_message_chunk"
                                                       :content {:type "text" :text "not ours"}}))
      {:ok {:stopReason "end_turn"}})))

(deftest a-tool-turn-answers-or-fails-with-a-reason
  (doseq [[grant chunks expected] [[#{"read"} ["version" "-42"] :succeeded]
                                   [#{"read"} [] :failed]
                                   [#{"read"} [" \n"] :failed]
                                   [#{} ["version" "-42"] :failed]]]
    (let [permission (atom nil)
          {:keys [factory]} (fixture {:prompt (tool-prompt permission (constantly nil) chunks)})
          [outcome updates] (turn! (d/driver factory grant) "Read VERSION and answer")
          allowed? (contains? grant "read")]
      (is (= {:result {:outcome {:outcome "selected" :optionId (if allowed? "allow" "deny")}}}
             @permission))
      (is (= (into ["I will read it."] (when allowed? chunks))
             (mapv :content (filter #(= :assistant (:role %)) updates))))
      (is (= expected (:state outcome)))
      (when (= :failed expected)
        (is (= :agy/empty-answer (:error outcome)))))))

(deftest a-native-tool-turn-reaches-collect-status-and-announces-its-lifecycle
  (doseq [[label chunks expected] [["answer" ["version" "-42"] :succeeded]
                                   ["empty" [" \n"] :failed]]]
    (let [id (str "test-agy-" label)
          seen (atom [])
          prompted (promise)
          resume (promise)
          gate #(do (deliver prompted true) (deref resume 10000 nil))
          {:keys [factory]} (fixture {:prompt (tool-prompt (atom nil) gate chunks)})
          entries (atom [])
          closed (atom false)
          release (doto (promise) (deliver true))
          sink (native-test/->StoreStub entries closed (promise) release false)
          control (native/control :agy (d/driver factory #{"read"}) (fn [_] {:ok sink}))
          backend (substrate/oauth-backend control (constantly :agy))
          status #(headless/headless-status backend {:id id} nil)
          emit! (fn [[kind payload :as event]]
                  (when (and (= id (:agent-id payload)) (= kind :headless/status-changed))
                    (swap! seen conj (:hivemind/shout (#'handlers/handle-headless-status-changed {} event))))
                  event)]
      ;; Run the actual effect projection, without touching the host registry
      ;; or lazily loading its network dependencies on the worker thread.
      (with-redefs [events/emit! emit!]
        (try
          (is (= id (headless/headless-spawn! backend {:id id} {:task "Read VERSION and answer"})))
          (is (true? (deref prompted 10000 false)))
          (is (= :working (:slave/status (status))))
          (is (= [:started] (mapv :event-type @seen)))
          (deliver resume true)
          (let [execution (first (vals @(:runs control)))
                handle (:handle execution)
                success? (= expected :succeeded)]
            (is (= expected (get-in (run/await-run control handle 10000) [:ok :run/state])))
            (is (not= ::timeout (deref (:worker execution) 10000 ::timeout)))
            ;; These are the fields consumed by the host's task-less collect.
            (let [collected (status)]
              (is (= expected (:run/state collected)))
              (is (= [:started (if success? :completed :error)] (mapv :event-type @seen)))
              (is (every? #(= (:run/id handle) (get-in % [:data :run-id])) @seen))
              (is @closed "terminal publication follows transcript close")
              (is (some #(= :tool (:transcript/role %)) @entries) "tool boundary is visible in transcript")
              (if success?
                (do (is (= "version-42" (get-in collected [:result :result])))
                    (is (= "version-42" (get-in (last @seen) [:data :result])))
                    (is (= "version-42" (substrate/final-assistant-text @entries))))
                (do (is (= :agy/empty-answer (get-in collected [:run/error :error/type])))
                    (is (str/includes? (get-in collected [:run/error :error/message]) "without a final assistant answer"))
                    (is (= :agy/empty-answer (get-in (last @seen) [:data :error/type])))
                    (is (nil? (:result collected)))))))
          (finally (deliver resume true)))))))

;; ---------------------------------------------------------------------------
;; Driver

(deftest a-turn-selects-model-and-level-and-answers
  (let [{:keys [state calls closed factory]}
        (fixture {:prompt (fn [{:keys [on-notification]}]
                            (on-notification (update-frame "other" {:sessionUpdate "agent_message_chunk"
                                                                    :content {:type "text" :text "hidden"}}))
                            (on-notification (update-frame "s-1" {:sessionUpdate "tool_call" :toolCallId "t1"
                                                                  :title "File VERSION" :kind "read"}))
                            (on-notification (update-frame "s-1" {:sessionUpdate "agent_message_chunk"
                                                                  :content {:type "text" :text "0.9."}}))
                            (on-notification (update-frame "s-1" {:sessionUpdate "agent_message_chunk"
                                                                  :content {:type "text" :text "1"}}))
                            {:ok {:stopReason "end_turn"}})})
        exec (-> (d/driver factory #{}) (worker/with-model "gemini-4-hydrogen-low"))
        [outcome out] (turn! exec "read VERSION")]
    (is (= {:state :succeeded} outcome))
    (is (= ["0.9." "1"] (map :content (filter #(= :assistant (:role %)) out)))
        "only the owned session's assistant text")
    (is (= "gemini-4-hydrogen" (get @state "model")) "the level suffix is split off")
    (is (= "low" (get @state "thought_level")))
    (is (= [] (:invalid @state)) "every outgoing frame validates against propolis")
    (is (= ["initialize" "session/new" "session/set_config_option" "session/set_config_option" "session/prompt"]
           (map first @calls)))
    (is (= {} (:clientCapabilities (second (first @calls)))) "no fs, no terminal claimed")
    (is (true? @closed))))

(deftest an-explicit-effort-wins-and-clamps
  (let [{:keys [state factory]} (fixture {})
        exec (-> (d/driver factory #{})
                 (worker/with-model "gemini-4-carbon-low")
                 (worker/with-effort :ultra))]
    (is (= :succeeded (:state (first (turn! exec "t")))))
    (is (= "gemini-4-carbon" (get @state "model")))
    (is (= "high" (get @state "thought_level")) "carbon stops at high")))

(deftest argon-accepts-a-thinking-level
  (testing "F6: gemini-4-argon carries LOW/MEDIUM/HIGH like carbon"
    (is (= [:low :medium :high] (agy/accepted-levels "gemini-4-argon")))
    (is (= {:thought-level "high"} (reasoning/effort-projection :agy "gemini-4-argon" :max)))
    (is (= {:thought-level "low"} (reasoning/effort-projection :agy "gemini-4-argon" :minimal)))))

(deftest a-dropped-thinking-level-is-observable
  (is (= [:max :high] (agy/dropped-level "gemini-4-carbon" :max)) "carbon clamps max to high")
  (is (= [:max :xhigh] (agy/dropped-level "gemini-4-hydrogen" :max)) "hydrogen clamps max to xhigh")
  (is (nil? (agy/dropped-level "gemini-4-hydrogen" :high)) "a carried level drops nothing")
  (is (= [:high nil] (agy/dropped-level "gemini-pro-orchestrator" :high)) "no level control, requested level dropped"))

(deftest a-missing-login-is-a-typed-failure-naming-the-fix
  (let [{:keys [calls factory]} (fixture {:auth-missing? true})
        [outcome _] (turn! (d/driver factory #{}) "t")]
    (is (= :failed (:state outcome)))
    (is (= :agy/login-required (:error outcome)))
    (is (str/includes? (:message outcome) "agy acp --login"))
    (is (not-any? #(= "session/prompt" (first %)) @calls) "no prompt is sent")))

(deftest a-refused-option-fails-the-run-before-the-prompt
  (let [state (atom {:invalid []}) calls (atom []) closed (atom false)
        base (agy-server state {})
        script (fn [method params cb]
                 (if (= method "session/set_config_option")
                   {:ok {:configOptions (config-options "gemini-4-neon" "high")}}
                   (base method params cb)))
        [outcome _] (turn! (worker/with-model (d/driver (->StubFactory state calls script closed) #{})
                                             "gemini-4-hydrogen")
                          "t")]
    (is (= :agy/option-unavailable (:error outcome)))
    (is (not-any? #(= "session/prompt" (first %)) @calls))))

(deftest a-turn-cap-stops-the-run
  (let [{:keys [factory]}
        (fixture {:prompt (fn [{:keys [on-notification]}]
                            (doseq [i (range 3)]
                              (on-notification (update-frame "s-1" {:sessionUpdate "tool_call"
                                                                    :toolCallId (str i) :title "x"})))
                            {:ok {:stopReason "end_turn"}})})]
    (is (= {:state :failed :error :run/turn-limit}
           (first (turn! (worker/with-turn-limit (d/driver factory #{}) 1) "t"))))))

(deftest an-unreadable-prompt-response-is-a-failed-turn
  (let [{:keys [factory]} (fixture {:prompt (fn [_] ^:invalid-on-purpose? {:ok {:stopReason "bogus"}})})]
    (is (= :agy/incomplete-turn (:error (first (turn! (d/driver factory #{}) "t")))))))

;; ---------------------------------------------------------------------------
;; Lifecycle: cancel closes, restore reuses (F7)

(deftest a-cancelled-run-still-closes-its-client
  (let [{:keys [factory closed calls]} (fixture {})
        out (atom [])
        outcome (worker/execute! (d/driver factory #{}) "run" "t" #(swap! out conj %) (constantly true))]
    (is (= {:state :cancelled} outcome))
    (is (true? @closed) "the finally's stop-and-await! closed the client")
    (is (not-any? #(= "session/prompt" (first %)) @calls) "a cancelled run sends no prompt")))

(deftest a-native-session-is-restored-without-a-new-session
  (let [{:keys [factory calls state]} (fixture {})
        out (atom [])
        outcome (worker/execute-session! (d/driver factory #{}) "run" "t" "saved-1"
                                         #(swap! out conj %) (constantly false))]
    (is (= :succeeded (:state outcome)))
    (is (= "saved-1" (:native-session outcome)))
    (is (not-any? #(= "session/new" (first %)) @calls) "no fresh session is opened")
    (is (some #(= "session/resume" (first %)) @calls) "the saved session is resumed")
    (is (= [] (:invalid @state)) "the restore frame validates")))

;; ---------------------------------------------------------------------------
;; Permission, through the client-request port

(def execute-request
  {:method "session/request_permission"
   :params {:sessionId "s-1"
            :toolCall {:toolCallId "c" :kind "execute" :title "ls"}
            :options [{:optionId "allow" :name "Allow" :kind "allow_once"}
                      {:optionId "deny" :name "Deny" :kind "reject_once"}]}})

(deftest permissions-follow-the-operator-grant
  (is (= {:result {:outcome {:outcome "selected" :optionId "deny"}}}
         (d/client-request #{} execute-request)) "read-only rejects")
  (is (= {:result {:outcome {:outcome "selected" :optionId "deny"}}}
         (d/client-request (agy/default-permit :read-write) execute-request))
      "write grant still does not run commands by default")
  (is (= {:result {:outcome {:outcome "selected" :optionId "allow"}}}
         (d/client-request #{"execute"} execute-request)) "an explicit permit allows")
  (is (= {:result {:outcome {:outcome "cancelled"}}}
         (d/client-request #{"execute"} {:method "session/request_permission" :params {:bogus 1}})))
  (is (contains? (d/client-request #{"execute"} {:method "fs/read_text_file" :params {}}) :error)
      "no fs capability is served")
  (testing "the permission port is reached during a turn"
    (let [seen (atom nil)
          {:keys [factory]} (fixture {:prompt (fn [{:keys [on-request]}]
                                                (reset! seen (on-request execute-request))
                                                {:ok {:stopReason "end_turn"}})})]
      (turn! (d/driver factory #{"execute"}) "t")
      (is (= "allow" (get-in @seen [:result :outcome :optionId]))))))

(deftest an-allow-always-is-never-selected
  (testing "F4: only allow_once is taken, never a standing allow_always"
    (let [params {:sessionId "s-1"
                  :toolCall {:toolCallId "c" :kind "execute" :title "ls"}
                  :options [{:optionId "always" :name "Always" :kind "allow_always"}
                            {:optionId "once" :name "Once" :kind "allow_once"}
                            {:optionId "deny" :name "Deny" :kind "reject_once"}]}]
      (is (= {:outcome {:outcome "selected" :optionId "once"}}
             (agy/permission-reply #{"execute"} params))))
    (testing "an allow_always with no allow_once is refused"
      (let [params {:sessionId "s-1"
                    :toolCall {:toolCallId "c" :kind "execute" :title "ls"}
                    :options [{:optionId "always" :name "Always" :kind "allow_always"}
                              {:optionId "deny" :name "Deny" :kind "reject_once"}]}]
        (is (= "deny" (get-in (agy/permission-reply #{"execute"} params) [:outcome :optionId])))))))

(deftest an-unknown-tool-kind-is-refused-even-with-a-write-grant
  (let [base {:sessionId "s-1"
              :options [{:optionId "allow" :name "Allow" :kind "allow_once"}
                        {:optionId "deny" :name "Deny" :kind "reject_once"}]}
        permit (agy/default-permit :read-write)]
    (testing "F4: a request with no toolCall.kind is refused, not treated as other"
      (is (= "deny" (get-in (agy/permission-reply permit (assoc base :toolCall {:toolCallId "c"}))
                            [:outcome :optionId])))
      (is (= :agy/permission-unknown-kind
             (:reason (agy/permission-reply permit (assoc base :toolCall {:toolCallId "c"}))))))
    (testing "a tool kind outside the closed set is refused"
      (is (= "deny" (get-in (agy/permission-reply permit (assoc base :toolCall {:toolCallId "c" :kind "teleport"}))
                            [:outcome :optionId]))))
    (testing "every kind in the closed set that is permitted is allowed"
      (doseq [k (disj agy/all-tool-kinds "execute")]
        (is (= "allow" (get-in (agy/permission-reply permit (assoc base :toolCall {:toolCallId "c" :kind k}))
                               [:outcome :optionId])))))))

(deftest a-denied-permission-is-recorded-and-kept-off-the-wire
  (let [denied (agy/permission-reply #{} (:params execute-request))]
    (is (true? (:denied? denied)))
    (is (= :agy/permission-denied (:reason denied)))
    (is (= "execute" (:kind denied))))
  (testing "the wire reply carries only the outcome, never the recording fields"
    (is (= {:result {:outcome {:outcome "selected" :optionId "deny"}}}
           (d/client-request #{} execute-request)))))

;; ---------------------------------------------------------------------------
;; Deadlines (F5)

(deftest a-request-that-never-replies-hits-the-wall-clock-deadline
  (let [client (reify
                 rpc/IJsonRpc
                 (send-request! [_ _ _] {:ok 1})
                 (await-response [_ _ _] {:error :rpc/timeout})
                 (forget-response! [_ _] {:ok nil})
                 (notify! [_ _ _] {:ok nil})
                 (close! [_] {:ok nil}))]
    (is (= :agy/request-timeout
           (:error (ex-data (is (thrown? Exception
                                         (d/await-reply! client {:ok 1 :deadline-ms 50} (constantly false))))))))))

(deftest stop-and-await-bounds-the-exit-wait
  (let [client (reify
                 rpc/IJsonRpc
                 (send-request! [_ _ _] {:ok 1})
                 (await-response [_ _ _] {:ok {}})
                 (forget-response! [_ _] {:ok nil})
                 (notify! [_ _ _] {:ok nil})
                 (close! [_] {:ok nil})
                 lifetime/IProcessExit
                 (await-exit! [_ _] false))]
    (is (= :driver/exit-timeout
           (:error (ex-data (is (thrown? Exception (rpc-driver/stop-and-await! client 50)))))))))

;; ---------------------------------------------------------------------------
;; Pure decisions

(deftest effort-projects-to-the-thinking-level
  (is (= {:thought-level "xhigh"} (reasoning/effort-projection :agy "gemini-4-hydrogen" :max)))
  (is (= {:thought-level "low"} (reasoning/effort-projection :agy "gemini-4-neon" :minimal)))
  (is (= {:thought-level "high"} (reasoning/effort-projection :agy "claude-opus-5-5" :xhigh)))
  (is (nil? (reasoning/effort-projection :agy "gemini-pro-orchestrator" :high)))
  (is (= {:model "gemini-4-hydrogen" :requested-level nil :thought-level nil}
         (agy/session-options "gemini-4-hydrogen" nil)))
  (is (= {:model "gemini-4-hydrogen" :requested-level :low :thought-level "low"}
         (agy/session-options "gemini-4-hydrogen-low" nil)) "a suffix names the level")
  (is (= {:model "gemini-pro-orchestrator" :requested-level :high :thought-level nil}
         (agy/session-options "gemini-pro-orchestrator" :high))))

(def paths {:binary "/opt/agy" :state "/home/op/.gemini" :workspace "/w" :home "/home/op"
            :bus "/run/user/1000/bus"})

(defn- index-of [v x] (.indexOf ^java.util.List (vec v) x))

(deftest the-launch-plan-binds-no-credential-and-proxies-the-bus
  (let [argv (:argv (agy/launch-plan paths))]
    (is (= ["/tmp/hive-runtime/agy" "acp" "--disable-telemetry"] (take-last 3 argv)))
    (is (not-any? #(str/includes? % "dangerously") argv) "permissions are never skipped")
    (testing "F2: only the credential-free config subtree is bound, read-only"
      (let [i (index-of argv "--ro-bind-try")]
        (is (some? i))
        (is (= ["--ro-bind-try" "/home/op/.gemini/config" "/home/op/.gemini/config"]
               (subvec (vec argv) i (+ i 3))))))
    (testing "F2: the CLI's own state is a fresh per-run tmpfs, never the operator's"
      (let [i (index-of argv "/home/op/.gemini/antigravity-cli")]
        (is (some? i))
        (is (= "--tmpfs" (nth argv (dec i))))))
    (testing "F2: the whole operator state dir is never a bind source"
      (let [bind-flags #{"--bind" "--ro-bind" "--bind-try" "--ro-bind-try" "--dev-bind"}]
        (is (not-any? (fn [i] (and (bind-flags (nth argv i))
                                   (= "/home/op/.gemini" (nth argv (inc i)))))
                      (range (dec (count argv))))))
      (is (not-any? #(= "/home/op/.gemini/oauth_creds.json" %) argv)))
    (testing "F3: the raw session bus is never bound; the proxy is"
      (is (not-any? #(= "/run/user/1000/bus" %) argv))
      (is (= "unix:path=/tmp/hive-dbus-proxy"
             (nth argv (inc (index-of argv "DBUS_SESSION_BUS_ADDRESS"))))))
    (testing "the workspace honours the mode"
      (is (= "--ro-bind" (nth argv (dec (index-of argv "/w")))))
      (is (= "--bind" (let [p (agy/launch-plan (assoc paths :workspace-mode :read-write))]
                        (nth (:argv p) (dec (index-of (:argv p) "/w")))))))
    (testing "a relative path is refused"
      (is (= :runtime/invalid-path
             (:error (ex-data (is (thrown? Exception (agy/launch-plan (assoc paths :bus "rel")))))))))))

(deftest the-bus-proxy-allowlists-only-the-secret-service
  ;; The proxy takes a DBus ADDRESS, not a path: given the bare socket path it
  ;; creates its socket and then resets every connection, which the CLI reports
  ;; as a missing login (measured 2026-12-10, xdg-dbus-proxy on the live host).
  (is (= ["/usr/bin/xdg-dbus-proxy" "unix:path=/run/user/1000/bus" "/tmp/x.sock" "--filter"
          "--talk=org.freedesktop.secrets" "--talk=org.freedesktop.DBus"]
         (agy/proxy-argv "/run/user/1000/bus" "/tmp/x.sock")))
  (is (= "unix:path=/tmp/x.sock" (agy/bus-address "/tmp/x.sock")))
  (is (str/starts-with? (agy/default-proxy-socket "/run/user/1000/bus") "/"))
  (is (= (agy/proxy-argv "/run/user/1000/bus" "/tmp/x.sock")
         (:argv (agy/proxy-launch-plan {:bus "/run/user/1000/bus" :proxy-socket "/tmp/x.sock"})))))

(deftest the-agy-namespaces-resolve-lazily
  (testing "F1: registry and rpc-driver reach agy without requiring it eagerly"
    (let [pair (registry/agy-namespaces)]
      (is (= 2 (count pair)))
      (is (= 'hive-agent.runtime.agy (ns-name (first pair))))
      (is (= 'hive-agent.runtime.agy-driver (ns-name (second pair)))))))

(deftest the-registration-admits-agy-subscriptions
  (is (registry/registered? :agy))
  (let [ports (subs/runtime-ports {:archive-directory (str (System/getProperty "java.io.tmpdir") "/agy-test-archive")
                                   :providers {:agy (assoc paths :permit #{"read"})}}
                                  (constantly true))]
    (is (contains? (:agent/run-adapters ports) :agy)))
  (is (thrown? Exception (subs/runtime-ports {:archive-directory "/tmp/x"
                                              :providers {:agy (dissoc paths :bus)}}
                                             (constantly true)))))

(deftest with-effort-binds-refuses-or-leaves-alone
  (let [{:keys [factory]} (fixture {})
        d (d/driver factory #{})]
    (is (identical? d (worker/with-effort d nil)))
    (is (= :high (:effort (worker/with-effort d :high))))
    (is (= :reasoning/invalid-effort
           (:error (ex-data (is (thrown? Exception (worker/with-effort d :extreme)))))))
    (testing "a driver with no effort control keeps running, the level logged as ignored"
      (let [plain (reify worker/INativeExecution (execute! [_ _ _ _ _] {:state :succeeded}))]
        (is (identical? plain (worker/with-effort plain :high)))))))

(deftest measured-agy-frames-validate-once-opaque-members-are-removed
  (testing "agy 1.5.25 sends _meta, rawInput and a string rawOutput; decoded with keyword keys"
    (let [init {:protocolVersion 1
                :agentCapabilities {:loadSession true :auth {:logout {}}
                                    :sessionCapabilities {:resume {} :close {}}
                                    :_meta {:antigravity {:tier true}}}
                :authMethods [{:id "oauth-personal" :name "Log in with Google"}]}
          note {:sessionId "s-1"
                :update {:sessionUpdate "tool_call_update" :toolCallId "c" :kind "read" :status "completed"
                         :rawInput {:Path "/w/VERSION"} :rawOutput "1: 1.0.53"}}]
      (is (m/validate schema/InitializeResponse init)
          "raw, too: since propolis 0.1.5 JsonKey admits the keyword keys a keywordizing decoder makes")
      (is (d/valid-frame? schema/InitializeResponse init))
      (is (d/owned-notification? {:method "session/update" :params note}))
      (is (= init (d/reply-value {:ok init} schema/InitializeResponse :x)) "the value itself is kept whole"))))

(deftest-contract-coverage agy-contract-coverage
  {:paths  ["src/hive_agent/runtime/agy.clj" "src/hive_agent/runtime/agy_driver.clj"]
   :exempt {}})

(deftest gemini-routes-on-antigravity-first
  (is (= :agy (:source (vendors/route-entry vendors/seed-table :google :substrate/oauth))))
  (is (= [:substrate/oauth :substrate/oauth-direct]
         (vendors/oauth-substrates vendors/seed-table :google))))

;; ---------------------------------------------------------------------------
;; Per-run loopback hive MCP bridge

(def ^:private bridge-mcp-request
  {:method "session/request_permission"
   :params {:sessionId "s-1"
            :toolCall {:toolCallId "m1" :name "call_mcp_tool" :kind "execute"
                       :title "MCP Tool memory"
                       :args {:ServerName "hive" :ToolName "memory"
                              :Arguments {:command "search" :query "x"}}}
            :options [{:optionId "always" :name "Always" :kind "allow_always"}
                      {:optionId "allow" :name "Allow" :kind "allow_once"}
                      {:optionId "deny" :name "Deny" :kind "reject_once"}]}})

(deftest bridge-permission-gate-is-exact-and-never-widens-cli-tools
  (testing "exact bridge server call is allowed via allow_once on read-only runs"
    (is (true? (agy/bridge-call? "hive" (:params bridge-mcp-request))))
    (is (= {:outcome {:outcome "selected" :optionId "allow"}}
           (agy/permission-reply #{} "hive" (:params bridge-mcp-request))))
    (is (= {:result {:outcome {:outcome "selected" :optionId "allow"}}}
           (d/client-request #{} "hive" bridge-mcp-request))))
  (testing "without an attached bridge, MCP calls are denied on read-only"
    (is (false? (agy/bridge-call? nil (:params bridge-mcp-request))))
    (is (= "deny" (get-in (agy/permission-reply #{} nil (:params bridge-mcp-request))
                          [:outcome :optionId]))))
  (testing "prefix guesses and foreign MCP server names are denied"
    (doseq [foreign ["hive_4c8cdc74" "hive-other" "other" ""]]
      (let [req (assoc-in bridge-mcp-request [:params :toolCall :args :ServerName] foreign)]
        (is (false? (agy/bridge-call? "hive" (:params req))))
        (is (= "deny" (get-in (agy/permission-reply #{} "hive" (:params req))
                              [:outcome :optionId]))))))
  (testing "CLI execute (run_command) is still denied even when a bridge is attached"
    (is (= "deny" (get-in (agy/permission-reply #{} "hive" (:params execute-request))
                          [:outcome :optionId]))))
  (testing "missing or unknown toolCall.kind is still denied even on matching ServerName"
    (let [no-kind (update-in bridge-mcp-request [:params :toolCall] dissoc :kind)]
      (is (= :agy/permission-unknown-kind
             (:reason (agy/permission-reply #{} "hive" (:params no-kind))))))))

(deftest launch-plan-masks-mcp-config-when-provided
  (let [plan (agy/launch-plan (assoc paths :mcp-config "/tmp/run-1/mcp_config.json"))
        argv (:argv plan)
        i    (index-of argv "/home/op/.gemini/config/mcp_config.json")]
    (is (pos? i))
    (is (= ["--ro-bind" "/tmp/run-1/mcp_config.json" "/home/op/.gemini/config/mcp_config.json"]
           (subvec (vec argv) (- i 2) (inc i)))))
  (is (= :runtime/invalid-path
         (:error (ex-data (is (thrown? Exception
                                       (agy/launch-plan (assoc paths :mcp-config "rel/mcp.json")))))))))

(defn- post-mcp [url auth-header payload]
  (let [client (java.net.http.HttpClient/newHttpClient)
        req    (.. (java.net.http.HttpRequest/newBuilder (java.net.URI/create url))
                   (header "Authorization" auth-header)
                   (header "Content-Type" "application/json")
                   (POST (java.net.http.HttpRequest$BodyPublishers/ofString (json/write-str payload)))
                   build)
        resp   (.send client req (java.net.http.HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode resp)
     :body   (json/read-str (.body resp) :key-fn keyword)}))

(defn- test-run-tools [dispatched]
  {:scope     (rt-scope/scope :hive-tools/read-only)
   :dispatch  (reify rt-dispatch/IToolDispatch
                (dispatch-call [_ tool args]
                  (swap! dispatched conj [tool args])
                  {:text (str "live:" tool ":" (:command args)) :error? false}))
   :surface   (reify rt-dispatch/IToolSurface
                (tool-schemas [_]
                  [{:name "memory" :description "Hive memory"
                    :inputSchema {:type "object" :properties {:command {:type "string"} :query {:type "string"}}}}
                   {:name "bash" :description "Shell"
                    :inputSchema {:type "object" :properties {:command {:type "string"}}}}]))
   :guard-ctx {:workspace "/tmp" :sandbox-root agy/sandbox-workspace}})

(deftest run-tools-bridge-attaches-serves-and-stops-on-every-exit
  (testing "happy path: session/new gets http McpServer, bridge serves scoped tools, stops in finally"
    (let [dispatched (atom [])
          probe      (atom {})
          state      (atom {:invalid []})
          calls      (atom [])
          closed     (atom false)
          factory    (->StubFactory
                      state calls
                      (agy-server state
                                  {:http-mcp? true
                                   :prompt    (fn [{:keys [on-request on-notification]}]
                                                (let [srv  (first (:mcp-servers @state))
                                                      auth (:value (first (:headers srv)))
                                                      url  (:url srv)]
                                                  (swap! probe assoc
                                                         :url url :auth auth
                                                         :bridge-perm (on-request bridge-mcp-request)
                                                         :cli-perm    (on-request execute-request)
                                                         :list        (post-mcp url auth {:jsonrpc "2.0" :id 1 :method "tools/list" :params {}})
                                                         :ok-call     (post-mcp url auth {:jsonrpc "2.0" :id 2 :method "tools/call"
                                                                                          :params {:name "memory" :arguments {:command "search" :query "hi"}}})
                                                         :bad-call    (post-mcp url auth {:jsonrpc "2.0" :id 3 :method "tools/call"
                                                                                          :params {:name "bash" :arguments {:command "id"}}})))
                                                (on-notification (update-frame "s-1" {:sessionUpdate "agent_message_chunk"
                                                                                      :content {:type "text" :text "ok"}}))
                                                {:ok {:stopReason "end_turn"}})})
                      closed)
          [outcome _] (turn! (d/driver factory #{} (test-run-tools dispatched)) "t")]
      (is (= {:state :succeeded} outcome))
      (is (= [] (:invalid @state)) "session/new with http McpServer validates against propolis")
      (is (= "allow" (get-in @probe [:bridge-perm :result :outcome :optionId])))
      (is (= "deny" (get-in @probe [:cli-perm :result :outcome :optionId])))
      (is (= ["memory"] (mapv :name (get-in @probe [:list :body :result :tools]))))
      (is (= "live:memory:search" (get-in @probe [:ok-call :body :result :content 0 :text])))
      (is (true? (get-in @probe [:bad-call :body :result :isError])))
      (is (= [["memory" {:command "search" :query "hi"}]] @dispatched))
      (is (thrown? java.net.ConnectException
                   (post-mcp (:url @probe) (:auth @probe) {:jsonrpc "2.0" :id 9 :method "ping"}))
          "endpoint is closed after run succeeds")))
  (testing "endpoint is closed on prompt failure and on cancellation"
    (let [state    (atom {:invalid []})
          factory  (->StubFactory state (atom [])
                                  (agy-server state {:http-mcp? true
                                                     :prompt    (fn [_] {:error :rpc/remote-error :code -32603})})
                                  (atom false))
          [outcome _] (turn! (d/driver factory #{} (test-run-tools (atom []))) "t")
          srv      (first (:mcp-servers @state))]
      (is (= :failed (:state outcome)))
      (is (some? srv))
      (is (thrown? java.net.ConnectException
                   (post-mcp (:url srv) (:value (first (:headers srv)))
                             {:jsonrpc "2.0" :id 1 :method "ping"}))))
    (let [state    (atom {:invalid []})
          cancel?  (atom false)
          factory  (->StubFactory state (atom [])
                                  (agy-server state {:http-mcp? true
                                                     :prompt    (fn [_]
                                                                  (reset! cancel? true)
                                                                  {:error :rpc/timeout})})
                                  (atom false))
          outcome  (worker/execute! (d/driver factory #{} (test-run-tools (atom [])))
                                    "run-cancel" "t" (fn [_]) #(deref cancel?))
          srv      (first (:mcp-servers @state))]
      (is (= {:state :cancelled} outcome))
      (is (some? srv))
      (is (thrown? java.net.ConnectException
                   (post-mcp (:url srv) (:value (first (:headers srv)))
                             {:jsonrpc "2.0" :id 1 :method "ping"})))))
  (testing "session/resume also receives the per-run http McpServer and closes it after"
    (let [{:keys [calls factory]} (fixture {:http-mcp? true})
          outcome (worker/execute-session! (d/driver factory #{} (test-run-tools (atom [])))
                                           "run-r" "t" "saved-1" (fn [_]) (constantly false))
          resume  (second (first (filter #(= "session/resume" (first %)) @calls)))
          srv     (first (:mcpServers resume))]
      (is (= :succeeded (:state outcome)))
      (is (= "http" (:type srv)))
      (is (= "hive" (:name srv)))
      (is (thrown? java.net.ConnectException
                   (post-mcp (:url srv) (:value (first (:headers srv)))
                             {:jsonrpc "2.0" :id 1 :method "ping"})))))
  (testing "agent without mcpCapabilities.http gets empty mcpServers and no bridge"
    (let [{:keys [calls factory]} (fixture {:http-mcp? false})
          [outcome _] (turn! (d/driver factory #{} (test-run-tools (atom []))) "t")
          new-call (second (first (filter #(= "session/new" (first %)) @calls)))]
      (is (= {:state :succeeded} outcome))
      (is (= [] (:mcpServers new-call)))))
  (testing "paths-driver honours :hive-tools/none by disabling the bridge"
    (let [{:keys [calls factory]} (fixture {:http-mcp? true})
          exec (d/paths-driver factory (assoc paths :hive-tools :hive-tools/none))
          [outcome _] (turn! exec "t")
          new-call (second (first (filter #(= "session/new" (first %)) @calls)))]
      (is (= {:state :succeeded} outcome))
      (is (= [] (:mcpServers new-call))))))
