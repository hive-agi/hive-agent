(ns hive-agent.swarm.ling-wave-test
  "End-to-end tests for the ling-wave aggregate + its MCP tool, driven fully
   offline through the EchoProvider over the real IHeadlessBackend. No network."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.admission]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-agent.swarm.mcp-tool :as mt]
            [hive-agent.swarm.tools.agent.kill :as kill]
            [hive-agent.swarm.kill-tree :as kill-tree]
            [hive-spi.swarm.spawn-store :as spawn-store]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.config :as config]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.headless-adapter :as ha]
            [hive-spi.addon.headless :as headless]
            [clojure.string :as str]
            [hive-agent.llm.router :as router]
            [hive-agent.llm.bedrock :as bedrock]))

(defn- echo-backend
  "An IHeadlessBackend whose lings answer from a scripted echo provider."
  [scripts]
  (ha/make-agentic-loop-backend
    (bba/make-bb-loop-factory {:provider (bbp/->echo scripts)})
    :echo-test #{:cap/multi-turn}))

(defn- echo-wave []
  (lw/->ling-wave (echo-backend [{:content "r0"} {:content "r1"}
                                 {:content "r2"} {:content "r3"}])))

(defn- stop-wave!
  "Test teardown: kill every wave WAVE still holds, so no member's turn runs
   during a later test, then restore the completion sink."
  [wave]
  (doseq [wave-id (keys @(:registry-atom wave))]
    (try (lw/wave-kill! wave wave-id) (catch Throwable _ nil)))
  (lw/dispose! wave))

(defn- fake-spawn-store
  "In-memory implementation of the production spawn registration port."
  [rows]
  (reify hive-spi.swarm.spawn-store/ISpawnStore
    (add-slave! [_ id attrs]
      (swap! rows assoc id (merge {:slave/id id :slave/status (:status attrs)
                                   :slave/parent (:parent attrs)} attrs)))
    (remove-slave! [_ id] (swap! rows dissoc id))
    (update-slave! [_ id attrs] (swap! rows update id merge attrs))
    (claims-for-slave [_ _] [])))

(defn- paused-backend
  "Fake provider backend that keeps each dispatch running until killed."
  [sessions fail-on]
  (reify headless/IHeadlessBackend
    (headless-id [_] :wave-test)
    (headless-spawn! [_ ctx _]
      (when (= fail-on (count @sessions))
        (throw (ex-info "spawn failed" {:id (:id ctx)})))
      (swap! sessions assoc (:id ctx) :running)
      (:id ctx))
    (headless-dispatch! [_ _ _] {:dispatched true})
    (headless-status [_ ctx _] {:slave/status (get @sessions (:id ctx))})
    (headless-kill! [_ ctx]
      (let [id (:id ctx) alive? (= :running (get @sessions id))]
        (swap! sessions assoc id :killed)
        {:id id :killed? alive?}))
    (headless-interrupt! [_ _] nil)))

(deftest wave-members-register-collect-and-kill-as-agent-tree
  (let [rows (atom {})
        sessions (atom {})
        store (fake-spawn-store rows)
        w (lw/->ling-wave (paused-backend sessions nil))]
    (try
      (with-redefs [lw/host-store (constantly store)]
        (let [h (lw/launch! w {:task "hold" :spawner "coordinator:test"
                               :providers [{:provider :venice} {:provider :groq}]})
              wid (:wave-id h)
              ids (mapv :ling-id (:members h))
              host {:get-slave #(get @rows %)
                    :all-slaves #(vals @rows)
                    :project-of-dir (constantly nil)
                    :kill-ling! (fn [id _]
                                  (if (= id wid)
                                    (lw/kill-registered-wave! id)
                                    (lw/kill-registered-member! id)))
                    :kill-via-editor! (constantly nil)
                    :run-for-agent (constantly nil)
                    :reap-run! (constantly nil)}]
          ;; Members name the SPAWNER as parent: sixth-sense matches a receptor's
          ;; parent exactly, so a member filed under the wave id would go silent
          ;; for the coordinator that launched it. Wave membership lives in
          ;; live-waves, which is how killing the wave root reaches the members.
          (is (= (set (conj ids wid))
                 (set (map :slave/id (filter #(= "coordinator:test" (:slave/parent %)) (vals @rows))))))
          (is (= [:working :working] (mapv #(get-in @rows [% :slave/status]) ids)))
          (is (every? (set (kill-tree/kill-plan (vals @rows) "coordinator:test")) (conj ids wid))
              "killing the coordinator cascades to the wave root and every member")
          (let [response (kill/handle-kill* host {:agent_id wid})]
            (is (not (:isError response)) (pr-str response))
            (is (= [:killed :killed] (mapv #(get @sessions %) ids)))
            (is (= [:killed :killed] (mapv #(get-in @rows [% :slave/status]) ids))))))
      (finally (stop-wave! w)))))

(deftest collecting-wave-marks-both-members-terminal
  (let [rows (atom {})
        store (fake-spawn-store rows)
        w (echo-wave)]
    (try
      (with-redefs [lw/host-store (constantly store)]
        (let [h (lw/launch! w {:task "ping" :providers [{:provider :venice}
                                                         {:provider :groq}]})
              out (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000})]
          (is (= [:completed :completed] (mapv :status out)))
          (is (= [:done :done]
                 (mapv #(get-in @rows [(:ling-id %) :slave/status]) (:members h))))
          (is (= :done (get-in @rows [(:wave-id h) :slave/status])))))
      (finally (stop-wave! w)))))

(deftest failed-spawn-removes-every-registered-wave-row
  (let [rows (atom {})
        sessions (atom {})
        w (lw/->ling-wave (paused-backend sessions 1))]
    (try
      (with-redefs [lw/host-store (constantly (fake-spawn-store rows))]
        (is (thrown? clojure.lang.ExceptionInfo
                     (lw/launch! w {:task "hold"
                                    :providers [{:provider :venice} {:provider :groq}]})))
        (is (empty? @rows))
        (is (empty? @(:registry-atom w)))
        (is (every? #(= :killed %) (vals @sessions))))
      (finally (stop-wave! w)))))

(deftest member-row-records-spawner-as-spawned-by
  ;; register-member! is the one seam launch and escalation respawn both use,
  ;; so driving it over a stub store covers both writes. No with-redefs.
  (let [register! #'lw/register-member!
        record!   #'lw/record-spawned-by!
        warnings  (atom [])
        capture   {:appenders {:capture {:enabled? true :min-level :warn
                                         :fn (fn [d] (swap! warnings conj (force (:msg_ d))))}}}]
    (testing "a known spawner lands on the member row as :slave/spawned-by"
      (let [rows (atom {})
            store (fake-spawn-store rows)]
        (register! store {:id "wave-x-m0" :provider :venice} "wave-x" "coordinator:abc")
        (is (= "coordinator:abc" (get-in @rows ["wave-x-m0" :slave/spawned-by])))
        (is (= "coordinator:abc" (get-in @rows ["wave-x-m0" :slave/parent])))))
    (testing "the wave root row records the spawner too"
      (let [rows (atom {"wave-x" {:slave/id "wave-x"}})]
        (is (true? (record! (fake-spawn-store rows) "wave-x" "coordinator:abc")))
        (is (= "coordinator:abc" (get-in @rows ["wave-x" :slave/spawned-by])))))
    (testing "an unknown spawner is warned, never written as \"\""
      (doseq [spawner [nil "" "  "]]
        (reset! warnings [])
        (let [rows (atom {})
              store (fake-spawn-store rows)]
          (taoensso.timbre/with-merged-config capture
            (register! store {:id "wave-y-m0" :provider :groq} "wave-y" spawner))
          (is (contains? @rows "wave-y-m0") "the member row is still written")
          (is (not (contains? (get @rows "wave-y-m0") :slave/spawned-by))
              (pr-str spawner))
          (is (some #(str/includes? % "spawner unknown") @warnings)
              (pr-str @warnings)))))
    (testing "no host store is a silent no-op"
      (is (false? (record! nil "wave-z" "coordinator:abc"))))))

(deftest member-cloud-creds-reach-only-their-own-provider-call
  (let [calls (atom [])
        a {:region "fake-region-a" :access-key "fake-key-a" :secret-key "fake-secret-a"}
        b {:region "fake-region-b" :access-key "fake-key-b" :secret-key "fake-secret-b"}
        default-provider (reify proto/ILLMProvider
                           (chat-completion [_ p]
                             (swap! calls conj [:default (:model p) p])
                             {:content "default"})
                           (chat-completion-stream [_ _] nil))
        router (hive-agent.llm.router/->llm-router
                {:providers {:bedrock default-provider}})
        backend (ha/make-agentic-loop-backend
                 (bba/make-bb-loop-factory {:provider router}) :fake #{:cap/multi-turn})
        w (lw/->ling-wave backend)]
    (try
      (with-redefs [hive-agent.llm.bedrock/make-provider
                    (fn [cred]
                      (reify proto/ILLMProvider
                        (chat-completion [_ p]
                          (swap! calls conj [cred (:model p) p])
                          {:content "fake-cloud"})
                        (chat-completion-stream [_ _] nil)))]
        (let [h (lw/launch! w {:task "test"
                               :providers [{:provider :bedrock :model "member-a" :llm-cred a}
                                           {:provider :bedrock :model "member-b" :llm-cred b}
                                           {:provider :bedrock :model "member-default"}]})
              out (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000 :poll-ms 10})]
          (is (every? #(= :completed (:status %)) out))
          (is (= {"member-a" a "member-b" b "member-default" :default}
                 (into {} (map (fn [[cred model _]] [model cred]) @calls))))
          (is (every? #(not (contains? (nth % 2) :llm-cred)) @calls))
          (is (not (str/includes? (pr-str out) "fake-secret")))))
      (finally (stop-wave! w)))))

(deftest mcp-wave-never-echoes-member-credentials
  (let [w (echo-wave)
        secret "fake-secret-for-wire"]
    (try
      (mt/set-wave! w)
      (let [resp (mt/handle-ling-wave
                  {:command "dispatch" :task "ping"
                   :providers [{:provider "bedrock" :llm_cred {"secret-key" secret}}]})]
        (is (not (:isError resp)) (pr-str resp))
        (is (not (str/includes? (:text resp) secret)))
        (is (not (str/includes? (pr-str (lw/wave-status w
                                            (:wave-id (first (vals @(:registry-atom w)))))) secret))))
      (let [resp (mt/handle-ling-wave
                  {:command "dispatch" :task "ping"
                   :providers [{:provider "bedrock" :llm_cred secret}]})]
        (is (:isError resp))
        (is (not (str/includes? (:text resp) secret))))
      (finally (mt/set-wave! nil) (stop-wave! w)))))

(deftest exhausted-lease-respawns-once-with-capped-resume
  (let [store (cp/memory-store)
        calls (atom [])
        provider (reify proto/ILLMProvider
                   (chat-completion [_ params]
                     (swap! calls conj (select-keys params [:model :messages]))
                     (if (= "cheap" (:model params))
                       {:tool_calls [{:id "handover-work" :type "function"
                                      :function {:name "noop" :arguments "{}"}}]}
                       {:content "successor finished"}))
                   (chat-completion-stream [_ _] nil))
        backend (ha/make-agentic-loop-backend
                 (bba/make-bb-loop-factory {:provider provider}) :fake #{:cap/multi-turn})
        w (lw/->ling-wave backend)]
    (try
      (with-redefs [config/resolve-chat-point-store (constantly store)]
        (let [h (lw/launch! w {:task "continue the task"
                               :providers [{:provider :venice :model "cheap"
                                            :turn-budget {:initial 1 :hard-cap 5
                                                          :escalation-ladder ["cheap" "strong"]}}]})
              out (first (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000 :poll-ms 10}))]
          (is (= :completed (:termination out)) (pr-str out))
          (is (= "successor finished" (get-in out [:result :result])))
          (is (= 3 (count @calls)) "initial, handover, successor; no third spawn")
          (is (= ["cheap" "cheap" "strong"] (mapv :model @calls)))
          (is (= "continue the task" (get-in (last @calls) [:messages 0 :content])))
          (is (= 2 (get-in out [:result :budget :initial])))
          (is (= 4 (get-in out [:result :budget :hard-cap]))
              "resumed lease adds at most two turns to the ancestor's two")
          (is (= 2 (count (cp/list-runs store))) "exactly one successor run")
          (is (= 1 (count (filter #(= :max-turns (:termination %))
                                  (vals @(:results-atom w))))))))
      (finally (stop-wave! w)))))

(deftest failed-escalation-spawn-keeps-original-and-collects-peers
  (let [store (cp/memory-store)
        provider (reify proto/ILLMProvider
                   (chat-completion [_ params]
                     (if (= "cheap" (:model params))
                       {:tool_calls [{:id "handover-work" :type "function"
                                      :function {:name "noop" :arguments "{}"}}]}
                       {:content "peer finished"}))
                   (chat-completion-stream [_ _] nil))
        delegate (ha/make-agentic-loop-backend
                  (bba/make-bb-loop-factory {:provider provider}) :fake #{:cap/multi-turn})
        backend (reify headless/IHeadlessBackend
                  (headless-id [_] (headless/headless-id delegate))
                  (headless-spawn! [_ ctx opts]
                    (if (str/ends-with? (:id ctx) "-e1")
                      (throw (ex-info "successor spawn refused" {:id (:id ctx)}))
                      (headless/headless-spawn! delegate ctx opts)))
                  (headless-dispatch! [_ ctx opts]
                    (headless/headless-dispatch! delegate ctx opts))
                  (headless-status [_ ctx status]
                    (headless/headless-status delegate ctx status))
                  (headless-kill! [_ ctx]
                    (headless/headless-kill! delegate ctx))
                  (headless-interrupt! [_ ctx]
                    (headless/headless-interrupt! delegate ctx)))
        w (lw/->ling-wave backend)]
    (try
      (with-redefs [config/resolve-chat-point-store (constantly store)]
        (let [h (lw/launch! w {:task "continue the task"
                               :providers [{:provider :venice :model "cheap"
                                            :turn-budget {:initial 1 :hard-cap 5
                                                          :escalation-ladder ["cheap" "strong"]}}
                                           {:provider :groq :model "strong"}]})
              out (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000 :poll-ms 10})
              exhausted (first out)
              peer (second out)]
          (is (= 2 (count out)))
          (is (= (:ling-id (first (:members h))) (:ling-id exhausted)))
          (is (= :max-turns (:termination exhausted)) (pr-str exhausted))
          (is (= "escalation respawn failed" (:escalation-error exhausted)))
          (is (= :completed (:termination peer)) (pr-str peer))
          (is (= "peer finished" (get-in peer [:result :result])))
          (is (= (mapv :ling-id (:members h))
                 (mapv :ling-id (:members (get @(:registry-atom w) (:wave-id h))))))
          (is (= 2 (count (cp/list-runs store))) "failed spawn did not start a successor")))
      (finally (stop-wave! w)))))

;; =============================================================================
;; ILingWave lifecycle
;; =============================================================================

(deftest launch-fans-across-members-and-collects
  (let [w (echo-wave)]
    (try
      (let [h (lw/launch! w {:task "ping"
                             :providers [{:provider :anthropic :profile "acctA"}
                                         {:provider :venice :model "qwen"}]
                             :strategy :wave/replicate})]
        (testing "one call spawns N members with distinct ids"
          (is (= 2 (:size h)))
          (is (= 2 (count (distinct (map :ling-id (:members h)))))))
        (testing "per-member provider/profile tracked on the handle"
          (is (= [:anthropic :venice] (mapv :provider (:members h))))
          (is (= "acctA" (:profile (first (:members h))))))
        (let [collected (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000})]
          (testing "collect folds an outcome per member"
            (is (= 2 (count collected)))
            (is (every? #(= :completed (:status %)) collected))
            (is (every? #(some? (get-in % [:result :result])) collected)))))
      (finally (stop-wave! w)))))

(deftest wave-status-reads-headless-native
  (let [w (echo-wave)]
    (try
      (let [h (lw/launch! w {:task "ping"
                             :providers [{:provider :venice} {:provider :groq}]
                             :strategy :wave/replicate})]
        (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000})
        (let [roster (lw/wave-status w (:wave-id h))]
          (is (= 2 (count roster)))
          (is (every? #(contains? #{:done :running :idle} (:status %)) roster))))
      (finally (stop-wave! w)))))

(deftest wave-kill-tears-down-members
  (let [w (echo-wave)]
    (try
      (let [h   (lw/launch! w {:task "ping" :providers [{:provider :venice}]})
            res (lw/wave-kill! w (:wave-id h))]
        (is (= (:wave-id h) (:wave-id res)))
        (is (= 1 (count (:killed res))))
        (is (nil? (lw/wave-status w (:wave-id h))) "wave dropped from registry"))
      (finally (stop-wave! w)))))

(deftest unknown-wave-id-is-nil
  (let [w (echo-wave)]
    (try
      (is (nil? (lw/wave-status w "nope")))
      (is (nil? (lw/wave-collect! w "nope" {})))
      (is (nil? (lw/wave-kill! w "nope")))
      (finally (stop-wave! w)))))

;; =============================================================================
;; MCP tool handler
;; =============================================================================

(defn- text->edn [resp] (read-string (:text resp)))

(deftest mcp-dispatch-collect-kill-roundtrip
  (let [w (echo-wave)]
    (try
      (mt/set-wave! w)
      (let [disp (text->edn
                   (mt/handle-ling-wave
                     {:command "dispatch" :task "summarize"
                      :providers [{:provider "anthropic" :profile "acctA"}
                                  {:provider "venice" :model "qwen"}]
                      :strategy "replicate"}))
            wid  (:wave-id disp)]
        (testing "dispatch coerces JSON string providers to keywords"
          (is (= 2 (:size disp)))
          (is (= [:anthropic :venice] (mapv :provider (:roster disp)))))
        (testing "collect folds outcomes for the wave"
          (let [coll (text->edn (mt/handle-ling-wave
                                  {:command "collect" :wave_id wid :timeout_ms 15000}))]
            (is (= wid (:wave-id coll)))
            (is (= 2 (count (:outcomes coll))))))
        (testing "kill tears down"
          (let [k (text->edn (mt/handle-ling-wave {:command "kill" :wave_id wid}))]
            (is (= 2 (count (:killed k)))))))
      (finally
        (mt/set-wave! nil)
        (stop-wave! w)))))

(deftest mcp-guard-surfaces-as-tool-error
  (let [w (echo-wave)]
    (try
      (mt/set-wave! w)
      (let [resp (mt/handle-ling-wave
                   {:command "dispatch" :task "x"
                    :providers [{:provider "anthropic"}]})]
        (is (:isError resp))
        (is (= :wave/invalid-spec (:error (text->edn resp)))))
      (finally
        (mt/set-wave! nil)
        (stop-wave! w)))))

(deftest mcp-unknown-command-errors
  (let [resp (mt/handle-ling-wave {:command "frobnicate"})]
    (is (:isError resp))
    (is (= :wave/unknown-command (:error (text->edn resp))))))

(deftest swarm-contribution-leaves-are-raw-fns
  (testing "nested `swarm ling-wave` leaves must be raw fns (cli leaf check is fn?)"
    (let [leaves (get-in mt/swarm-contribution ["ling-wave" :handler])]
      (is (= #{:dispatch :status :collect :kill :provision :watch} (set (keys leaves))))
      (is (every? fn? (vals leaves)) "vars would fail (fn? node) and not dispatch"))))

(deftest a-latch-with-no-expected-count-is-refused-not-defaulted
  (testing "`expected` used to default to 0, and a 0-member latch reads complete

           So a caller who could not pass the parameter was told the wave had
           FINISHED before any member started. That is worse than an error: a
           wrong answer wearing the shape of a right one. Measured live on
           2026-09-05 through `swarm ling-wave provision`, which returned
           {:done 0 :expected 0 :pending 0 :complete? true}.

           Refusing needs no NATS, so this runs offline."
    (doseq [verb ["provision" "watch"]]
      (let [resp (mt/handle-ling-wave {:command verb :wave_id "w-no-expected"})
            body (text->edn resp)]
        (is (:isError resp) (str verb " must refuse a missing :expected"))
        (is (= :wave/no-expected (:error body)))
        (is (re-find #"complete\? true" (str (get-in body [:details :hint])))
            "the hint must say WHY zero is refused"))
      (let [resp (mt/handle-ling-wave {:command verb :wave_id "w" :expected 0})]
        (is (:isError resp) (str verb " must refuse an explicit zero"))))))

(deftest an-unsendable-parameter-names-the-tool-that-can-send-it
  (testing "the nested swarm route cannot carry :providers, so saying so is the fix

           `contribute-commands!` adds routing without extending the swarm
           tool's static inputSchema, so `swarm ling-wave dispatch` can never
           supply :providers and always answers :wave/no-providers. Without
           this note that is indistinguishable from a forgotten argument, and
           there is no spelling of the call that would have worked."
    (let [body (text->edn (mt/handle-ling-wave {:command "dispatch" :task "x"}))]
      (is (= :wave/no-providers (:error body)))
      (is (re-find #"standalone `ling-wave` tool" (str (get-in body [:details :note])))))
    (let [body (text->edn (mt/handle-ling-wave {:command "provision" :wave_id "w"}))]
      (is (re-find #"standalone `ling-wave` tool" (str (get-in body [:details :note])))))))

(deftest swarm-contribution-carries-the-standalone-params
  (testing "the nested route can only receive what its contribution declares"
    (let [params (get-in mt/swarm-contribution ["ling-wave" :params])]
      (is (contains? params "providers"))
      (is (contains? params "expected"))
      (is (contains? params "allow_shared_profile"))
      (is (not (contains? params "command")) "the root owns `command`")
      (is (= (dissoc (get-in mt/tool-def [:inputSchema :properties]) "command") params)
          "one definition, projected — not a second copy to drift"))))

(deftest a-member-that-ends-on-the-error-rail-folds-as-failed
  (testing "measured live 2026-09-07: two members died on turn 1 and collect said
            :completed for both. The event that carried them was
            :headless/dispatch-completed, because the adapter read 'the loop
            returned' as success. The echo script below ends the loop on its
            error rail; the fold must say so, and say why."
    (let [w (lw/->ling-wave
              (echo-backend [{:error {:reason "boom"}} {:error {:reason "boom"}}]))]
      (try
        (let [h   (lw/launch! w {:task "ping" :providers [{:provider :venice}]})
              out (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000})]
          (is (= 1 (count out)))
          (is (= :failed (:status (first out))))
          (is (string? (:error-message (first out))) "collect says WHY"))
        (finally (stop-wave! w))))))

(deftest the-mcp-tool-refuses-an-unroutable-provider-at-dispatch
  (let [w (echo-wave)]
    (try
      (mt/set-wave! w)
      (let [resp (mt/handle-ling-wave {:command "dispatch" :task "x"
                                       :providers [{:provider "openai-compat"}]})
            body (text->edn resp)]
        (is (:isError resp))
        (is (= :wave/invalid-spec (:error body)))
        (is (= :wave/unknown-provider (get-in body [:details :error])))
        (is (seq (get-in body [:details :available])) "the refusal lists what would route"))
      (finally (mt/set-wave! nil) (stop-wave! w)))))

(deftest an-off-policy-member-refuses-the-wave-before-any-member-starts
  ;; GUARD-ROUTE-PIN: the members' resolved
  ;; routes pass the host's spawn admission before any row or process.
  (let [rows (atom {})
        sessions (atom {})
        w (lw/->ling-wave (paused-backend sessions nil))]
    (try
      (with-redefs [lw/host-store (constantly (fake-spawn-store rows))]
        (binding [hive-agent.swarm.admission/*admission*
                  (constantly (fn [{:keys [provider]}]
                                (when (= "groq" (some-> provider name))
                                  {:message "groq is off policy"})))]
          (let [e (try (lw/launch! w {:task "hold" :spawner "coordinator:test"
                                      :providers [{:provider :venice} {:provider :groq}]})
                       nil
                       (catch clojure.lang.ExceptionInfo e e))]
            (is (some? e))
            (is (= :spawn/off-policy (:error (ex-data e))))
            (is (= [1] (map :member (:refusals (ex-data e)))))
            (is (empty? @sessions) "no member started")
            (is (empty? @rows) "no row registered"))))
      (finally (stop-wave! w)))))
