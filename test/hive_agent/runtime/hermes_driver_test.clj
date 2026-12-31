(ns hive-agent.runtime.hermes-driver-test
  "The Hermes driver against a stub ACP server through the ports: the stub is
   an IRpcRuntimeFactory whose IJsonRpc validates every frame the driver sends
   against propolis.acp.v1.schema and answers with frames that validate too.
   No with-redefs, no process, and never the real Hermes code from
   clones-ref.

   The stub IS the wire: every reply is round-tripped through JSON with
   keyword keys first (what the real rpc layer does), so a _meta arrives
   keyword-keyed exactly as it does in production."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-agent.runtime.acp :as acp]
            [hive-agent.runtime.hermes :as hermes]
            [hive-agent.runtime.hermes-driver :as d]
            [hive-agent.runtime.lifetime :as lifetime]
            [hive-agent.runtime.process :as process]
            [hive-agent.runtime.registry :as registry]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.rpc-driver :as rpc-driver]
            [hive-agent.runtime.subscriptions :as subs]
            [hive-agent.runtime.worker :as worker]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]
            [propolis.acp.v1.schema :as schema]))

;; ---------------------------------------------------------------------------
;; Stub ACP server

(def request-schemas
  {"initialize"     schema/InitializeRequest
   "session/new"    schema/NewSessionRequest
   "session/prompt" schema/PromptRequest})

(def response-schemas
  {"initialize"   schema/InitializeResponse
   "session/new"  schema/NewSessionResponse
   "session/prompt" schema/PromptResponse})

(defn hermes-auth-methods
  "The adapter's advertised auth methods (acp_adapter/auth.py): the configured
   provider as an agent-managed method when credentials resolve, plus the
   terminal-setup method `hermes-setup`."
  [{:keys [provider]}]
  (cond-> []
    provider (conj {:id provider :name (str provider " runtime credentials")})
    true (conj {:type "terminal" :id "hermes-setup" :name "Configure Hermes provider"
                :args ["--setup"]})))

(defn hermes-server
  "A scripted `hermes acp`: STATE is an atom the stub records into. OPTS
   :provider the configured provider id (nil: no login, authenticate refuses);
   :terminal-only? advertises ONLY the terminal-setup method (credentials
   exist, the provider's agent-managed method is not offered);
   :http-mcp? advertises mcpCapabilities {:http true}; :prompt runs
   (fn [callbacks] reply) during session/prompt.

   Every reply is round-tripped through JSON with keyword keys first, as the
   rpc layer decodes it."
  [state {:keys [provider terminal-only? http-mcp? prompt]}]
  (fn [method params callbacks]
    (let [advertised  (if terminal-only?
                        (hermes-auth-methods {:provider nil})
                        (hermes-auth-methods {:provider provider}))
          configured? (boolean provider)
          reply (case method
                  "initialize" {:ok {:protocolVersion 1
                                     :agentInfo {:name "hermes-agent" :version "0.9"}
                                     :agentCapabilities (cond-> {:loadSession true
                                                                 :sessionCapabilities {:resume {} :fork {} :list {} :close {}}
                                                                 :promptCapabilities {:image true}}
                                                          http-mcp? (assoc :mcpCapabilities {:http true}))
                                     :authMethods advertised}}
                  "authenticate" (if (and (string? (:methodId params))
                                          (or (= "hermes-setup" (:methodId params))
                                              (= provider (:methodId params)))
                                          configured?)
                                   {:ok {}}
                                   {:error :rpc/remote-error :code -32000})
                  "session/new" (do (swap! state assoc :mcp-servers (:mcpServers params))
                                    {:ok {:sessionId "s-1" :configOptions []}})
                  "session/resume" (do (swap! state assoc :mcp-servers (:mcpServers params))
                                       {:ok {}})
                  "session/prompt" ((or prompt (fn [_] {:ok {:stopReason "end_turn"}})) callbacks)
                  {:error :rpc/remote-error :code -32601})
          reply (if (and (:ok reply) (not (:invalid-on-purpose? (meta reply))))
                  (update reply :ok #(json/read-str (json/write-str %) :key-fn keyword))
                  reply)]
      (when-let [s (get response-schemas method)]
        (when (and (:ok reply) (not (:invalid-on-purpose? (meta reply))))
          (assert (m/validate s (acp/normalize-meta (:ok reply)))
                  (str "stub reply invalid " method))))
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
     :factory (->StubFactory state calls (hermes-server state opts) closed)}))

(defn update-frame [session update]
  {:method "session/update" :params {:sessionId session :update update}})

(defn turn! [execution task]
  (let [out (atom [])]
    [(worker/execute! execution "run" task #(swap! out conj %) (constantly false)) @out]))

;; ---------------------------------------------------------------------------
;; Driver: the four frames and the turn

(deftest a-turn-authenticates-opens-a-session-and-prompts
  (let [{:keys [state calls closed factory]}
        (fixture {:provider "openrouter"
                  :http-mcp? true
                  :prompt (fn [{:keys [on-notification]}]
                            (on-notification (update-frame "other" {:sessionUpdate "agent_message_chunk"
                                                                    :content {:type "text" :text "hidden"}}))
                            (on-notification (update-frame "s-1" {:sessionUpdate "tool_call" :toolCallId "t1"
                                                                  :title "Run shell" :kind "execute"}))
                            (on-notification (update-frame "s-1" {:sessionUpdate "agent_message_chunk"
                                                                  :content {:type "text" :text "done"}}))
                            {:ok {:stopReason "end_turn" :_meta {"hermes" {"sessionId" "h-1"}}}})})
        exec (d/driver factory :read-only)
        [outcome out] (turn! exec "say hi")]
    (is (= {:state :succeeded} outcome))
    (is (= ["done"] (map :content out)) "only the owned session's text")
    (is (= [] (:invalid @state)) "every outgoing frame validates against propolis")
    (is (= ["initialize" "authenticate" "session/new" "session/prompt"] (map first @calls)))
    (is (= {:methodId "openrouter"} (second (second @calls))) "the agent-managed method wins")
    (is (true? @closed))))

(deftest a-missing-provider-is-a-typed-failure-naming-the-fix
  (let [{:keys [calls factory]} (fixture {:provider nil})
        [outcome _] (turn! (d/driver factory :read-only) "t")]
    (is (= :failed (:state outcome)))
    (is (= :hermes/login-required (:error outcome)))
    (is (str/includes? (:message outcome) "hermes acp --setup"))
    (is (not-any? #(= "session/new" (first %)) @calls) "no session is opened")
    (is (not-any? #(= "session/prompt" (first %)) @calls) "no prompt is sent")))

(deftest the-terminal-setup-method-is-sent-when-only-it-is-advertised
  (testing "authenticate path: the adapter advertises ONLY hermes-setup"
    (let [{:keys [calls factory]} (fixture {:provider "openrouter" :terminal-only? true})
          [outcome _] (turn! (d/driver factory :read-only) "t")]
      (is (= :succeeded (:state outcome)) "terminal-setup authenticate is acknowledged once credentials exist")
      (is (= {:methodId "hermes-setup"} (second (second @calls)))
          "the terminal-setup method id is what reaches the wire")))
  (testing "auth-method-id prefers the provider method, falls back to the first id"
    (is (= "hermes-setup" (hermes/auth-method-id {:authMethods [{:type "terminal" :id "hermes-setup"}]})))
    (is (= "openrouter" (hermes/auth-method-id {:authMethods [{:type "terminal" :id "hermes-setup"}
                                                              {:id "openrouter"}]})))
    (is (nil? (hermes/auth-method-id {})))))

(deftest a-prompt-with-a-tool-call-and-permission-request-is-answered-through-the-ports
  (let [permission {:method "session/request_permission"
                    :params {:sessionId "s-1"
                             :toolCall {:toolCallId "t1" :kind "execute" :title "ls"}
                             :options [{:optionId "allow_once" :name "Allow once" :kind "allow_once"}
                                       {:optionId "deny" :name "Deny" :kind "reject_once"}]}}
        seen (atom nil)
        {:keys [factory]} (fixture {:provider "openrouter"
                                    :prompt (fn [{:keys [on-request]}]
                                              (reset! seen (on-request permission))
                                              {:ok {:stopReason "end_turn"}})})
        [outcome _] (turn! (d/driver factory :read-write "/tmp/hive-workspace") "t")]
    (is (= :succeeded (:state outcome)))
    (is (= {:result {:outcome {:outcome "selected" :optionId "allow_once"}}} @seen)
        "a write grant selects the first allowing option"))
  (testing "a read-only run cancels a permission request"
    (let [seen (atom nil)
          permission {:method "session/request_permission"
                      :params {:sessionId "s-1"
                               :toolCall {:toolCallId "t1" :kind "execute" :title "ls"}
                               :options [{:optionId "allow_once" :name "Allow once" :kind "allow_once"}]}}
          {:keys [factory]} (fixture {:provider "openrouter"
                                      :prompt (fn [{:keys [on-request]}]
                                                (reset! seen (on-request permission))
                                                {:ok {:stopReason "end_turn"}})})
          _ (turn! (d/driver factory :read-only) "t")]
      (is (= {:result {:outcome {:outcome "cancelled"}}} @seen))))
  (testing "an unserved client method throws"
    (is (thrown? Exception
                 (d/client-request :read-only nil {:method "terminal/create" :params {}})))))

(deftest a-cancelled-turn-degrades-to-cancelled-and-closes-its-client
  (let [{:keys [factory closed]} (fixture {:provider "openrouter"})
        out (atom [])
        outcome (worker/execute! (d/driver factory :read-only) "run" "t" #(swap! out conj %) (constantly true))]
    (is (= {:state :cancelled} outcome))
    (is (true? @closed) "the finally's stop-and-await! closed the client"))
  (testing "a cancelled prompt response settles as cancelled"
    (let [{:keys [factory]} (fixture {:provider "openrouter"
                                      :prompt (fn [_] {:ok {:stopReason "cancelled"}})})
          [outcome _] (turn! (d/driver factory :read-only) "t")]
      (is (= {:state :cancelled} outcome))))
  (testing "a prompt response that does not validate is an incomplete turn"
    (let [{:keys [factory]} (fixture {:provider "openrouter"
                                      :prompt (fn [_] ^:invalid-on-purpose? {:ok {:stopReason "bogus"}})})
          [outcome _] (turn! (d/driver factory :read-only) "t")]
      (is (= :hermes/incomplete-turn (:error outcome))))))

(deftest a-turn-cap-stops-the-run
  (let [{:keys [factory]}
        (fixture {:provider "openrouter"
                  :prompt (fn [{:keys [on-notification]}]
                            (doseq [i (range 3)]
                              (on-notification (update-frame "s-1" {:sessionUpdate "tool_call"
                                                                    :toolCallId (str i) :title "x"})))
                            {:ok {:stopReason "end_turn"}})})]
    (is (= {:state :failed :error :run/turn-limit}
           (first (turn! (worker/with-turn-limit (d/driver factory :read-only) 1) "t"))))))

(deftest a-native-session-is-restored-without-a-new-session
  (let [{:keys [factory calls state]} (fixture {:provider "openrouter"})
        out (atom [])
        outcome (worker/execute-session! (d/driver factory :read-only) "run" "t" "saved-1"
                                         #(swap! out conj %) (constantly false))]
    (is (= :succeeded (:state outcome)))
    (is (= "saved-1" (:native-session outcome)))
    (is (not-any? #(= "session/new" (first %)) @calls) "no fresh session is opened")
    (is (some #(= "session/resume" (first %)) @calls) "the saved session is resumed")
    (is (= [] (:invalid @state)) "the restore frame validates")))

(deftest a-runtime-that-cannot-open-is-a-failed-outcome-not-an-escaped-error
  (let [broken (reify rpc-driver/IRpcRuntimeFactory
                 (open-runtime! [_ _] (throw (ex-info "launch failed" {:error :runtime/launch-failed}))))
        [outcome _] (turn! (d/driver broken :read-only) "t")]
    (is (= :failed (:state outcome)) "the launch is INSIDE the try: no NPE escapes execute!")
    (is (= :runtime/launch-failed (:error outcome))))
  (testing "a runtime factory that returns nil fails the outcome rather than escaping"
    (let [nilly (reify rpc-driver/IRpcRuntimeFactory (open-runtime! [_ _] nil))
          [outcome _] (turn! (d/driver nilly :read-only) "t")]
      (is (= :failed (:state outcome))))))

;; ---------------------------------------------------------------------------
;; PR 324 + the non-map _meta regression: shared decode of a prompt response

(deftest a-prompt-response-with-a-non-empty-meta-is-the-turn-it-is
  (let [response {:stopReason "end_turn" :_meta {:k "v"}}]
    (is (= :succeeded (acp/prompt-run-state response))
        "keywordized _meta keys do not make a valid response a failed turn")
    (is (= :succeeded (acp/prompt-run-state {:stopReason "end_turn" :_meta {"k" "v"}})))
    (is (= "end_turn" (:stopReason (acp/decode-prompt-response response))))
    (is (= {"k" "v"} (:_meta (acp/decode-prompt-response response)))
        "_meta is decoded through the propolis schema: string keys")
    (is (nil? (acp/decode-prompt-response {:stopReason "bogus"})))
    (is (= :failed (acp/prompt-run-state {:stopReason "bogus"})))
    (is (= :cancelled (acp/prompt-run-state {:stopReason "cancelled" :_meta {:a 1 :b [2]}})))))

(deftest a-non-map-meta-reads-as-absent-and-keeps-the-turn
  (testing "JSON null, a list, a string, a number and a boolean are all legal non-map _meta"
    (doseq [meta-value [nil [] "x" 7 true]]
      (is (= :succeeded (acp/prompt-run-state {:stopReason "end_turn" :_meta meta-value}))
          (str "end_turn with _meta " (pr-str meta-value)))
      (is (= :cancelled (acp/prompt-run-state {:stopReason "cancelled" :_meta meta-value}))
          (str "cancelled with _meta " (pr-str meta-value)))
      (is (= {:stopReason "end_turn"} (acp/decode-prompt-response {:stopReason "end_turn" :_meta meta-value}))
          "a non-map _meta is DROPPED, reading as if it were absent")))
  (testing "the wire form {\"stopReason\":\"end_turn\",\"_meta\":null} decodes to {:_meta nil}"
    (let [decoded (json/read-str "{\"stopReason\":\"end_turn\",\"_meta\":null}" :key-fn keyword)]
      (is (= {:stopReason "end_turn" :_meta nil} decoded))
      (is (= :succeeded (acp/prompt-run-state decoded)))))
  (testing "a namespaced _meta key keeps its whole name (no collision)"
    (let [decoded (json/read-str "{\"stopReason\":\"end_turn\",\"_meta\":{\"a/b\":1,\"b\":2}}" :key-fn keyword)]
      (is (= {"a/b" 1 "b" 2} (:_meta (acp/decode-prompt-response decoded))))
      (is (= :succeeded (acp/prompt-run-state decoded))))))

(deftest a-turn-whose-prompt-response-carries-meta-succeeds-end-to-end
  (let [{:keys [factory]} (fixture {:provider "openrouter"
                                    :prompt (fn [_] {:ok {:stopReason "end_turn"
                                                          :_meta {:hermes {:sessionId "h-1"}}}})})
        [outcome _] (turn! (d/driver factory :read-only) "t")]
    (is (= :succeeded (:state outcome))))
  (testing "a null _meta on the wire is still a succeeded turn end-to-end"
    (let [{:keys [factory]} (fixture {:provider "openrouter"
                                      :prompt (fn [_] {:ok {:stopReason "end_turn" :_meta nil}})})
          [outcome _] (turn! (d/driver factory :read-only) "t")]
      (is (= :succeeded (:state outcome))))))

;; ---------------------------------------------------------------------------
;; stringify-keys: the namespace is kept

(deftest stringify-keys-keeps-the-whole-key
  (is (= {"a/b" 1} (acp/stringify-keys {:a/b 1}))
      "a namespaced keyword keeps its namespace (no collision with :b)")
  (is (= {"a/b" 1 "b" 2} (acp/stringify-keys {:a/b 1 :b 2})))
  (is (= {"x" {"a/b" [1 {"c/d" 2}]}} (acp/stringify-keys {:x {:a/b [1 {:c/d 2}]}})))
  (is (= {"n" 1} (acp/stringify-keys {"n" 1})) "string keys pass through")
  (is (= "x" (acp/stringify-keys "x"))))

;; ---------------------------------------------------------------------------
;; Goldens: the frames the driver writes, and the responses it reads

(defn- recorded-frames
  "Every frame one successful turn sent, in order (MCP bridge attached)."
  []
  (let [{:keys [factory calls]} (fixture {:provider "openrouter" :http-mcp? true})]
    (turn! (d/driver factory :read-only) "hello")
    (vec @calls)))

(defn- prompt-response-table
  "What prompt-run-state makes of each response shape: including the PR 324
   non-empty _meta case, keywordized and string-keyed, and the non-map _meta
   cases (nil, [], string, number, bool)."
  []
  (into (sorted-map)
        (for [[label response] [[:end-turn {:stopReason "end_turn"}]
                                [:end-turn-meta {:stopReason "end_turn" :_meta {:k "v"}}]
                                [:end-turn-meta-strings {:stopReason "end_turn" :_meta {"k" "v"}}]
                                [:end-turn-meta-nil {:stopReason "end_turn" :_meta nil}]
                                [:end-turn-meta-empty-vec {:stopReason "end_turn" :_meta []}]
                                [:end-turn-meta-string {:stopReason "end_turn" :_meta "x"}]
                                [:end-turn-meta-number {:stopReason "end_turn" :_meta 7}]
                                [:end-turn-meta-bool {:stopReason "end_turn" :_meta true}]
                                [:end-turn-meta-ns-key {:stopReason "end_turn" :_meta {:a/b 1 :b 2}}]
                                [:cancelled {:stopReason "cancelled"}]
                                [:cancelled-meta {:stopReason "cancelled" :_meta {:a 1}}]
                                [:cancelled-meta-nil {:stopReason "cancelled" :_meta nil}]
                                [:refusal {:stopReason "refusal"}]
                                [:bogus {:stopReason "bogus"}]
                                [:missing {}]
                                [:not-a-map "end_turn"]]]
          [label {:run-state (acp/prompt-run-state response)
                  :decoded   (acp/decode-prompt-response response)}])))

(defn- auth-choice-table
  "What auth-method-id picks from each advertised authMethods vector."
  []
  (into (sorted-map)
        (for [[label methods] [[:provider-then-terminal [{:id "openrouter" :name "OpenRouter"}
                                                        {:type "terminal" :id "hermes-setup" :name "Setup"}]]
                               [:terminal-only [{:type "terminal" :id "hermes-setup" :name "Setup"}]]
                               [:none []]
                               [:absent nil]]]
          [label (hermes/auth-method-id (if methods {:authMethods methods} {}))])))

(defn- hermes-wire []
  {:frames (recorded-frames)
   :prompt-responses (prompt-response-table)
   :auth-choice (auth-choice-table)})

(deftest-golden hermes-acp-wire-is-pinned
  "test/golden/runtime/hermes-acp-wire.edn"
  (hermes-wire))

;; ---------------------------------------------------------------------------
;; Launch plan: HERMES_HOME isolated per ling

(def operator-paths {:binary "/opt/hermes/bin/hermes" :state "/home/op/.hermes"
                     :workspace "/w" :home "/home/op"})

(def paths (assoc operator-paths :hermes-home "/tmp/hive-hermes-home.1"))

(defn- index-of [v x] (.indexOf ^java.util.List (vec v) x))

(deftest the-launch-plan-isolates-hermes-home-per-ling
  (let [argv (:argv (hermes/launch-plan paths))]
    (is (= ["/tmp/hive-runtime/hermes" "acp"] (take-last 2 argv)))
    (is (not-any? #(str/includes? % "dangerously") argv) "permissions are never skipped")
    (testing "the per-run HERMES_HOME is bound writable; the operator's state is never bound whole"
      (let [i (index-of argv "/tmp/hive-hermes-home.1")]
        (is (some? i))
        (is (= "--bind" (nth argv (dec i))))
        (is (= "/tmp/hive-runtime/hermes-home" (nth argv (inc i)))))
      (let [bind-flags #{"--bind" "--ro-bind" "--bind-try" "--ro-bind-try" "--dev-bind"}]
        (is (not-any? (fn [i] (and (bind-flags (nth argv i))
                                   (= "/home/op/.hermes" (nth argv (inc i)))))
                      (range (dec (count argv)))))))
    (testing "only the operator's credential files are overmounted read-only"
      (doseq [f [".env" "config.yaml"]]
        (let [i (index-of argv (str "/home/op/.hermes/" f))]
          (is (some? i))
          (is (= ["--ro-bind-try" (str "/home/op/.hermes/" f) (str "/tmp/hive-runtime/hermes-home/" f)]
                 (subvec (vec argv) (- i 1) (+ i 2)))))))
    (testing "HERMES_HOME points at the per-run home and the operator's MCP is skipped"
      (is (= "/tmp/hive-runtime/hermes-home" (nth argv (inc (index-of argv "HERMES_HOME")))))
      (is (= "1" (nth argv (inc (index-of argv "HERMES_ACP_SKIP_CONFIGURED_MCP"))))))
    (testing "the configured paths are exactly the operator's (hermes-home is per-run, never configured)"
      (is (= #{:binary :state :workspace :home} (:required-paths (registry/subscription :hermes)))))
    (testing "the workspace honours the mode"
      (is (= "--ro-bind" (nth argv (dec (index-of argv "/w")))))
      (is (= "--bind" (let [p (hermes/launch-plan (assoc paths :workspace-mode :read-write))]
                        (nth (:argv p) (dec (index-of (:argv p) "/w")))))))
    (testing "a relative path is refused"
      (is (= :runtime/invalid-path
             (:error (ex-data (is (thrown? Exception (hermes/launch-plan (assoc paths :hermes-home "rel")))))))))))

(deftest a-launch-plan-without-a-per-run-home-is-refused
  (testing ":hermes-home is REQUIRED by launch-plan; nil is refused, never `--bind nil`"
    (is (= :runtime/invalid-path
           (:error (ex-data (is (thrown? Exception (hermes/launch-plan operator-paths)))))))
    (is (= :runtime/invalid-path
           (:error (ex-data (is (thrown? Exception (hermes/launch-plan (assoc operator-paths :hermes-home nil))))))))
    (is (not-any? nil? (:argv (hermes/launch-plan paths)))
        "no nil argv element ever reaches ProcessBuilder")))

;; ---------------------------------------------------------------------------
;; start! / unique-home / reap-home!: the per-run home lives and dies

(defn stub-rpc-client
  "A minimal IJsonRpc that answers nothing: enough to construct a HermesClient."
  []
  (reify
    rpc/IJsonRpc
    (send-request! [_ _ _] {:ok 1})
    (await-response [_ _ _] {:ok {}})
    (forget-response! [_ _] {:ok nil})
    (notify! [_ _ _] {:ok nil})
    (close! [_] {:ok nil})
    lifetime/IProcessExit
    (await-exit! [_ _] true)))

(deftest unique-home-allocates-a-fresh-existing-directory
  (let [a (hermes/unique-home)
        b (hermes/unique-home)]
    (is (not= a b) "each run gets its own directory")
    (is (hermes/home-alive? a))
    (is (hermes/home-alive? b))
    (spit (str a "/state.db") "wal")
    (is (true? (hermes/home-alive? a)))
    (let [client (hermes/->HermesClient (stub-rpc-client) a)]
      (rpc/close! client)
      (is (false? (hermes/home-alive? a)) "close! reaps the per-run HERMES_HOME (state.db and all)"))
    (is (true? (hermes/home-alive? b)))))

(deftest start!-allocates-a-home-and-binds-it
  (let [launched (atom nil)
        launcher (reify process/IProcessLauncher
                   (launch-process! [_ plan]
                     (reset! launched plan)
                     (proxy [Process] []
                       (getInputStream [] (java.io.ByteArrayInputStream. (byte-array 0)))
                       (getOutputStream [] (java.io.ByteArrayOutputStream.))
                       (getErrorStream [] (java.io.ByteArrayInputStream. (byte-array 0)))
                       (waitFor [] 0)
                       (exitValue [] 0)
                       (destroy [] nil)
                       (destroyForcibly [] this))))
        client (hermes/start! launcher operator-paths {})]
    (is (instance? hive_agent.runtime.hermes.HermesClient client)
        "start! constructs a HermesClient")
    (let [home (:home client)
          argv (:argv @launched)]
      (is (string? home) "start! allocated a per-run HERMES_HOME")
      (is (hermes/home-alive? home))
      (is (= home (nth argv (inc (index-of argv "--bind"))))
          "the per-run home is the --bind source in the launched argv")
      (rpc/close! client)
      (is (false? (hermes/home-alive? home)) "close! reaps the home"))))

(deftest start!-reaps-the-home-when-the-launch-fails
  (let [home-seen (atom nil)
        launcher (reify process/IProcessLauncher
                   (launch-process! [_ plan]
                     (let [argv (:argv plan)]
                       (reset! home-seen (nth argv (inc (index-of argv "--bind")))))
                     (throw (ex-info "no bwrap" {:error :runtime/launch-failed}))))
        thrown (try (hermes/start! launcher operator-paths {}) nil
                    (catch Throwable t t))]
    (is (some? thrown) "a launch failure throws")
    (is (string? @home-seen) "the home was allocated before the failed launch")
    (is (false? (hermes/home-alive? @home-seen)) "the failed launch REAPED the per-run home")))

(deftest start!-is-a-defined-var-the-registry-driver-resolves
  (testing "finding 1: start! is a DEFINED var and rpc-driver resolves it to a fn"
    (is (fn? @(resolve 'hive-agent.runtime.hermes/start!)) "start! resolves to a function")
    (is (contains? (ns-interns 'hive-agent.runtime.hermes) 'start!))
    (is (ifn? (requiring-resolve 'hive-agent.runtime.hermes/start!))))
  (testing "unique-home and reap-home! are defined vars (a deletion fails a test)"
    (is (fn? @(resolve 'hive-agent.runtime.hermes/unique-home)))
    (is (fn? @(resolve 'hive-agent.runtime.hermes/reap-home!)))))

;; ---------------------------------------------------------------------------
;; Registry: lazy registration + the binary check

(deftest the-hermes-namespaces-resolve-lazily
  (let [pair (registry/hermes-namespaces)]
    (is (= 2 (count pair)))
    (is (= 'hive-agent.runtime.hermes (ns-name (first pair))))
    (is (= 'hive-agent.runtime.hermes-driver (ns-name (second pair))))
    (is (true? (registry/hermes-available?)))))

(deftest hermes-available-checks-the-binary-is-executable
  (let [dir (str (java.nio.file.Files/createTempDirectory "hermes-bin" (into-array java.nio.file.attribute.FileAttribute [])))
        exe (str dir "/hermes")
        f (java.io.File. ^String exe)]
    (try
      (is (false? (registry/hermes-available? (assoc operator-paths :binary exe)))
          "a missing binary is NOT available")
      (spit f "#!/bin/sh\n")
      (is (false? (registry/hermes-available? (assoc operator-paths :binary exe)))
          "a non-executable file is NOT available")
      (.setExecutable f true)
      (is (true? (registry/hermes-available? (assoc operator-paths :binary exe)))
          "an executable file IS available")
      (is (false? (registry/hermes-available? (assoc operator-paths :binary nil))))
      (is (false? (registry/hermes-available? (assoc operator-paths :binary "/nope/hermes"))))
      (finally
        (.delete f)
        (.delete (java.io.File. ^String dir))))))

(deftest a-missing-hermes-binary-disables-only-hermes
  (let [settings {:archive-directory (str (System/getProperty "java.io.tmpdir") "/hermes-test-archive")
                  :providers {:hermes (assoc operator-paths :binary "/nope/hermes")}}
        exists? (constantly true)]
    (testing "hermes with a missing binary is SKIPPED, not fatal"
      (let [ports (subs/runtime-ports settings exists?)]
        (is (some? ports))
        (is (not (contains? (:agent/run-adapters ports) :hermes)))))
    (testing "an invalid hermes shape still throws when hermes IS available"
      (is (thrown? Exception (subs/runtime-ports {:archive-directory "/tmp/x"
                                                  :providers {:hermes (assoc (dissoc operator-paths :home) :binary "/usr/bin/true")}}
                                                 exists?))))))

(deftest the-registration-admits-hermes-subscriptions
  (is (registry/registered? :hermes))
  (is (some? (:available? (registry/subscription :hermes)))
      "the hermes spec carries an :available? predicate so a missing binary disables only it")
  (let [ports (subs/runtime-ports {:archive-directory (str (System/getProperty "java.io.tmpdir") "/hermes-test-archive")
                                   :providers {:hermes (assoc paths :binary "/usr/bin/true")}}
                                  (constantly true))]
    (is (contains? (:agent/run-adapters ports) :hermes))))

(deftest a-driver-refuses-invalid-arguments
  (let [{:keys [factory]} (fixture {})]
    (is (thrown? Exception (d/driver :not-a-factory)))
    (is (thrown? Exception (d/driver factory :bogus-mode)))
    (is (thrown? Exception (d/driver factory :read-write "relative/ws")))))

;; ---------------------------------------------------------------------------
;; Trifecta over the changed public boundary: the prompt response reader

(deftrifecta decode-prompt-response
  hive-agent.runtime.acp/decode-prompt-response
  {:golden-path "test/golden/runtime/hermes-prompt-response.edn"
   :cases       {"end-turn"           {:stopReason "end_turn"}
                 "end-turn-meta"     {:stopReason "end_turn" :_meta {:k "v"}}
                 "end-turn-meta-str" {:stopReason "end_turn" :_meta {"k" "v"}}
                 "end-turn-meta-deep" {:stopReason "end_turn" :_meta {:hermes {:sessionId "h-1"}}}
                 "end-turn-meta-nil" {:stopReason "end_turn" :_meta nil}
                 "end-turn-meta-vec" {:stopReason "end_turn" :_meta []}
                 "end-turn-meta-string" {:stopReason "end_turn" :_meta "x"}
                 "end-turn-meta-nsis" {:stopReason "end_turn" :_meta {:a/b 1 :b 2}}
                 "cancelled"         {:stopReason "cancelled"}
                 "cancelled-meta"    {:stopReason "cancelled" :_meta {:a 1 :b [2 {:c 3}]}}
                 "cancelled-meta-nil" {:stopReason "cancelled" :_meta nil}
                 "refusal"           {:stopReason "refusal"}
                 "bogus"             {:stopReason "bogus"}
                 "missing"           {}
                 "nil"               nil}
   :gen         (gen/elements [{:stopReason "end_turn"}
                               {:stopReason "cancelled"}
                               {:stopReason "end_turn" :_meta {:k "v"}}
                               {:stopReason "refusal" :_meta {"a" 1}}
                               {:stopReason "end_turn" :_meta nil}
                               {:stopReason "end_turn" :_meta []}
                               {:stopReason "end_turn" :_meta {:hermes {:sessionId "h-1"}}}
                               {:stopReason "bogus"}
                               {}
                               nil])
   :pred        (fn [out]
                  (or (nil? out)
                      (and (map? out)
                           (contains? #{"end_turn" "max_tokens" "max_turn_requests" "refusal" "cancelled"}
                                      (:stopReason out))
                           (or (nil? (:_meta out))
                               (and (map? (:_meta out))
                                    (every? string? (keys (:_meta out))))))))
   :mutations   [["always-nil" (fn [_] nil)]
                 ["drop-the-meta" (fn [r] (when r (dissoc r :_meta)))]
                 ["keywordize-the-meta" (fn [r] (when (and r (map? (:_meta r)))
                                                  (update r :_meta #(into {} (map (fn [[k v]] [(keyword k) v])) %))))]
                 ["name-the-meta-key" (fn [r] (when (and r (map? (:_meta r)))
                                                (update r :_meta #(into {} (map (fn [[k v]] [(name k) v])) %))))]]})

(deftest-contract-coverage hermes-contract-coverage
  {:paths ["src/hive_agent/runtime/hermes.clj" "src/hive_agent/runtime/hermes_driver.clj"]
   :exempt {}})
