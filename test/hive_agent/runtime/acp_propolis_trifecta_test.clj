(ns hive-agent.runtime.acp-propolis-trifecta-test
  "runtime.acp on propolis: the three mappings it now reads from propolis,
   pinned golden + property + mutation.

   - stop table:      ACP StopReason -> run outcome (prompt-run-state)
   - capabilities:    workspace mode -> ClientCapabilities (port-derived)
   - update projection: every ACP v1 SessionUpdate kind -> public / tool / dropped"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.runtime.acp :as acp]
            [propolis.capability :as capability]
            [propolis.core.lifecycle :as lifecycle]))

;; =============================================================================
;; Stop table
;; =============================================================================

(defn stop-outcome
  "prompt-run-state over one prompt response: the trifecta's target."
  [response]
  (acp/prompt-run-state response))

(defn- cancelled-is-failure
  "The pre-propolis risk: a cancelled turn read as a failed run."
  [response]
  (if (= "end_turn" (:stopReason response)) :succeeded :failed))

(defn- budget-stop-is-success
  "A max_tokens stop read as a finished turn."
  [response]
  (case (:stopReason response)
    ("end_turn" "max_tokens") :succeeded
    "cancelled" :cancelled
    :failed))

(deftest a-prompt-response-with-meta-reads-by-its-stop-reason
  (testing "rpc decodes JSON keys as keywords, so _meta arrives keyword-keyed;
            the stop reason alone decides the outcome (PR 324 review)"
    (is (= :succeeded (acp/prompt-run-state {:stopReason "end_turn" :_meta {:k "v"}})))
    (is (= :cancelled (acp/prompt-run-state {:stopReason "cancelled" :_meta {:trace {:id 1}}})))
    (is (= :failed (acp/prompt-run-state {:_meta {:k "v"}})))))

(deftrifecta stop-table
  hive-agent.runtime.acp-propolis-trifecta-test/stop-outcome
  {:golden-path "test/golden/runtime/acp-stop-table.edn"
   :cases       {:end-turn          {:stopReason "end_turn"}
                 :max-tokens        {:stopReason "max_tokens"}
                 :max-turn-requests {:stopReason "max_turn_requests"}
                 :refusal           {:stopReason "refusal"}
                 :cancelled         {:stopReason "cancelled"}
                 :unknown-reason    {:stopReason "paused"}
                 :missing-reason    {}
                 :not-a-map         "end_turn"
                 :nil               nil}
   :gen         (gen/one-of [(gen/fmap (fn [r] {:stopReason r}) (gen/elements lifecycle/acp-stop-reasons))
                             (gen/fmap (fn [r] {:stopReason r}) gen/string-alphanumeric)
                             gen/any-equatable])
   :pred        #{:succeeded :failed :cancelled}
   :num-tests   300
   :mutations   [["cancelled-is-failure" cancelled-is-failure]
                 ["budget-stop-is-success" budget-stop-is-success]]})

(deftest every-v1-stop-reason-is-read-through-the-propolis-table
  (doseq [reason lifecycle/acp-stop-reasons]
    (is (= (lifecycle/stop-reason->run-state reason)
           (acp/prompt-run-state {:stopReason reason}))
        reason)))

;; =============================================================================
;; Capability builder
;; =============================================================================

(defn caps-of
  "client-capabilities over one workspace mode: the trifecta's target."
  [mode]
  (acp/client-capabilities mode))

(defn- advertise-terminal
  "A client claiming a terminal it does not implement (ACP-CLIENTCAP-002)."
  [_mode]
  {:fs {:readTextFile true :writeTextFile true} :terminal true})

(defn- advertise-nothing-read-only
  "Read-only advertising {}: the agent then loses its writer (measured)."
  [mode]
  (if (= :read-write mode) {:fs {:readTextFile true :writeTextFile true}} {}))

(deftrifecta capability-builder
  hive-agent.runtime.acp-propolis-trifecta-test/caps-of
  {:golden-path "test/golden/runtime/acp-client-capabilities.edn"
   :cases       {:read-only  :read-only
                 :read-write :read-write}
   :gen         (gen/elements [:read-only :read-write])
   :pred        (fn [caps] (capability/acp-client-honest? (acp/client :read-write "/w") caps))
   :num-tests   50
   :mutations   [["advertise-terminal" advertise-terminal]
                 ["advertise-nothing-read-only" advertise-nothing-read-only]]})

(deftest capabilities-are-derived-from-the-ports-the-client-serves
  (doseq [mode [:read-only :read-write]]
    (is (= (capability/acp-client-capabilities (acp/client mode)) (acp/client-capabilities mode)))
    (is (capability/acp-client-honest? (acp/client mode) (acp/client-capabilities mode))))
  (testing "a claim without its port is not honest"
    (is (not (capability/acp-client-honest? (acp/client :read-only) {:terminal true})))))

;; =============================================================================
;; SessionUpdate projection over every v1 kind
;; =============================================================================

(defn- notification
  "A schema-valid session/update for session OWNED carrying one update KIND."
  [kind]
  {:method "session/update"
   :params {:sessionId "owned"
            :update (cond-> {:sessionUpdate kind}
                      (#{"user_message_chunk" "agent_message_chunk" "agent_thought_chunk"} kind)
                      (assoc :content {:type "text" :text (str kind " text")})
                      (#{"tool_call" "tool_call_update"} kind)
                      (assoc :toolCallId "t1" :title "read"))}})

(defn projection
  "What the client makes of one notification carrying KIND: the public text,
   whether it is a tool step, and the role. The trifecta's target."
  [kind]
  (let [n (notification kind)]
    {:public (acp/public-update "owned" n)
     :tool-step? (acp/tool-call-start? "owned" n)
     :role (acp/update-role (get-in n [:params :update]))}))

(defn- thoughts-leak
  "The pre-fix risk: every text chunk, thoughts included, enters the transcript."
  [kind]
  (let [n (notification kind)
        text (get-in n [:params :update :content :text])]
    {:public (when text {:role :assistant :content text})
     :tool-step? (acp/tool-call-start? "owned" n)
     :role (acp/update-role (get-in n [:params :update]))}))

(defn- update-counts-as-step
  "Progress on a call already counted read as a new tool step."
  [kind]
  (assoc (projection kind) :tool-step? (contains? #{"tool_call" "tool_call_update"} kind)))

(defn- unknown-kind-throws
  "An unknown kind refused with an exception instead of ignored."
  [kind]
  (if (contains? acp/update-roles kind)
    (projection kind)
    (throw (ex-info "unknown SessionUpdate" {:kind kind}))))

(deftrifecta session-update-projection
  hive-agent.runtime.acp-propolis-trifecta-test/projection
  {:golden-path "test/golden/runtime/acp-session-update-projection.edn"
   :cases       (assoc (into {} (map (fn [k] [(keyword k) k])) acp/session-update-kinds)
                       :unknown-future-kind "future_kind_update")
   :gen         (gen/one-of [(gen/elements acp/session-update-kinds) gen/string-alphanumeric])
   :pred        (fn [{:keys [public tool-step? role]}]
                  (and (or (nil? public) (= :assistant (:role public)))
                       (boolean? tool-step?)
                       (#{:public-text :tool-step :private :ignored} role)))
   :num-tests   300
   :mutations   [["thoughts-leak" thoughts-leak]
                 ["update-counts-as-step" update-counts-as-step]
                 ["unknown-kind-throws" unknown-kind-throws]]})

(deftest every-v1-kind-has-a-role-and-malformed-input-is-ignored
  (is (= (set acp/session-update-kinds) (set (keys acp/update-roles))))
  (testing "malformed notifications are dropped at the edge, never thrown on"
    (doseq [bad [nil {} {:method "session/update"}
                 {:method "session/update" :params {:sessionId 7 :update {:sessionUpdate "agent_message_chunk"}}}
                 {:method "session/update" :params {:sessionId "owned" :update "agent_message_chunk"}}
                 {:method "session/update" :params {:sessionId "owned"
                                                    :update {:sessionUpdate "agent_message_chunk"
                                                             :content {:type "image" :data "AA=="}}}}]]
      (is (nil? (acp/public-update "owned" bad)) (pr-str bad))
      (is (false? (acp/tool-call-start? "owned" bad)) (pr-str bad)))))

;; =============================================================================
;; Replay: one scripted ACP turn, every kind interleaved, foreign session mixed in
;; =============================================================================

(deftest replaying-a-turn-yields-only-owned-public-text-and-new-tool-steps
  (let [own (map notification acp/session-update-kinds)
        foreign (map #(assoc-in (notification %) [:params :sessionId] "foreign") acp/session-update-kinds)
        events (interleave own foreign)]
    (is (= [{:role :assistant :content "agent_message_chunk text"}]
           (keep #(acp/public-update "owned" %) events)))
    (is (= 1 (count (filter #(acp/tool-call-start? "owned" %) events))))
    (is (= :succeeded (acp/prompt-run-state {:stopReason "end_turn"})))))
