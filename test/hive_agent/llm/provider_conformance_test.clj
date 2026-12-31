(ns hive-agent.llm.provider-conformance-test
  "LSP conformance across every provider body builder.

   Each provider speaks a different wire shape, but they are substitutable
   behind the same `params` contract, so they owe the same guarantee: whatever
   history they are handed, the body they emit must not declare a tool call
   with no answering tool result. Anthropic, OpenAI-compatible APIs and Bedrock
   Converse all reject that with a 400.

   The providers are DATA — a vector of profiles, each naming its builder and
   how to read tool ids out of its own shape. Adding a provider is a new entry,
   not a new test (OCP). A shape that carries no structured tool ids declares
   `:tool-ids nil` and is exempt from the pairing law explicitly, rather than
   silently passing it."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.bedrock :as bedrock]
            [hive-agent.llm.codec.anthropic-body :as codec]
            [hive-agent.llm.openrouter :as openrouter]
            [hive-agent.llm.vertex :as vertex]))

;; =============================================================================
;; Shape readers — one pair per wire vocabulary, not per provider
;; =============================================================================

(def ^:private anthropic-shape
  {:uses    (fn [body] (->> body :messages (mapcat :content)
                            (filter #(= "tool_use" (:type %))) (keep :id) set))
   :results (fn [body] (->> body :messages (mapcat :content)
                            (filter #(= "tool_result" (:type %))) (keep :tool_use_id) set))})

(def ^:private openai-shape
  {:uses    (fn [body] (->> body :messages (mapcat :tool_calls) (keep :id) set))
   :results (fn [body] (->> body :messages (filter #(= "tool" (:role %)))
                            (keep :tool_call_id) set))})

(def ^:private converse-shape
  {:uses    (fn [body] (->> body :messages (mapcat :content)
                            (keep :toolUse) (keep :toolUseId) set))
   :results (fn [body] (->> body :messages (mapcat :content)
                            (keep :toolResult) (keep :toolUseId) set))})

;; =============================================================================
;; Provider profiles — behaviour as data (DIP)
;; =============================================================================

(def providers
  [{:id       :anthropic
    :build    (fn [msgs] (codec/build-request-body
                          {:model "claude-opus-5" :enable-cache false :messages msgs}))
    :tool-ids anthropic-shape}

   {:id       :openrouter
    :build    (fn [msgs] (#'openrouter/build-request-body {:messages msgs} "some/model" {}))
    :tool-ids openai-shape}

   {:id       :bedrock-claude
    :build    (fn [msgs] (:body (#'bedrock/dispatch-body-builder
                                 {:model "anthropic.claude-3-5-sonnet" :messages msgs})))
    :tool-ids anthropic-shape}

   {:id       :bedrock-converse
    :build    (fn [msgs] (:body (#'bedrock/dispatch-body-builder
                                 {:model "meta.llama3-70b" :messages msgs})))
    :tool-ids converse-shape}

   {:id       :vertex-claude
    :build    (fn [msgs] (#'vertex/dispatch-body-builder
                          :claude {:model "claude-opus-5" :messages msgs}))
    :tool-ids anthropic-shape}

   {:id       :vertex-openai-shim
    :build    (fn [msgs] (#'vertex/dispatch-body-builder
                          :openai-shim {:model "meta/llama" :messages msgs}))
    :tool-ids openai-shape}

   ;; Gemini flattens tool traffic into plain text parts — its body carries no
   ;; structured tool ids, so the pairing law is not expressible on it. Exempt
   ;; explicitly; it still gets the orphan-dropping half of normalize.
   {:id       :vertex-gemini
    :build    (fn [msgs] (#'vertex/dispatch-body-builder
                          :gemini {:model "gemini-2.0" :messages msgs}))
    :tool-ids nil}])

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- assistant-calling [& ids]
  {:role "assistant" :content "calling"
   :tool_calls (mapv (fn [id] {:id id :type "function"
                               :function {:name "f" :arguments "{}"}}) ids)})

(defn- tool-result [id] {:role "tool" :tool_call_id id :content "ok"})

;; =============================================================================
;; The law
;; =============================================================================

(defn- dangling-ids
  "Tool ids the built body declares but never answers."
  [{:keys [build tool-ids]} msgs]
  (let [body (build msgs)]
    (set/difference ((:uses tool-ids) body) ((:results tool-ids) body))))

(def ^:private id-bearing
  (filterv :tool-ids providers))

(deftest every-provider-closes-a-dangling-tool-call
  (testing "a history whose tool call is never answered still leaves the wire balanced"
    (doseq [{:keys [id] :as provider} id-bearing]
      (let [msgs [{:role "user" :content "go"} (assistant-calling "d1")]]
        (is (empty? (dangling-ids provider msgs))
            (str id " emitted an unanswered tool call"))))))

(deftest every-provider-drops-an-orphan-tool-result
  (testing "a tool result answering nothing does not reach the wire"
    (doseq [{:keys [id tool-ids] :as provider} id-bearing]
      (let [body ((:build provider) [{:role "user" :content "go"} (tool-result "ghost")])]
        (is (not (contains? ((:results tool-ids) body) "ghost"))
            (str id " forwarded an orphan tool result"))))))

(deftest every-provider-preserves-a-balanced-exchange
  (testing "a well-formed exchange survives intact"
    (doseq [{:keys [id tool-ids] :as provider} id-bearing]
      (let [body ((:build provider) [{:role "user" :content "go"}
                                     (assistant-calling "t1")
                                     (tool-result "t1")])]
        (is (= #{"t1"} ((:uses tool-ids) body)) (str id " lost the tool call"))
        (is (= #{"t1"} ((:results tool-ids) body)) (str id " lost the tool result"))))))

(deftest gemini-is-exempt-but-still-builds
  (testing "the shape without tool ids is declared exempt, not silently passing"
    (let [gemini (first (filter #(= :vertex-gemini (:id %)) providers))]
      (is (nil? (:tool-ids gemini)))
      (is (seq (:contents ((:build gemini) [{:role "user" :content "go"}
                                            (assistant-calling "d1")])))))))

(deftest the-suite-actually-covers-the-fleet
  (testing "every provider family is represented, and most carry tool ids"
    (is (= #{:anthropic :openrouter :bedrock-claude :bedrock-converse
             :vertex-claude :vertex-openai-shim :vertex-gemini}
           (set (map :id providers))))
    (is (= 6 (count id-bearing)))))

;; =============================================================================
;; Property — the law holds for messy histories, on every provider
;; =============================================================================

(def ^:private gen-messy-history
  (gen/let [n     (gen/choose 1 4)
            steps (gen/vector
                   (gen/elements
                    [[{:role "user" :content "go"} (assistant-calling "ok1") (tool-result "ok1")]
                     [{:role "user" :content "go"} (assistant-calling "dangle1")]
                     [{:role "user" :content "go"} (tool-result "orphan1")]
                     [{:role "assistant" :content "plain"}]
                     [{:role "system" :content "sys"} {:role "user" :content "hi"}]])
                   n)]
    (vec (apply concat steps))))

(defspec pairing-law-holds-for-every-provider 60
  (prop/for-all [msgs gen-messy-history]
    (every? (fn [provider] (empty? (dangling-ids provider msgs))) id-bearing)))
