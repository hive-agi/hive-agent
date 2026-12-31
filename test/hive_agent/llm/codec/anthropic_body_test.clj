(ns hive-agent.llm.codec.anthropic-body-test
  "Invariant: `build-request-body` is the single seam every Anthropic-family
   provider (anthropic, bedrock, vertex) passes through, so a body it produces
   is sendable BY CONSTRUCTION — tool pairs balanced, no unroutable role — no
   matter what produced the message array.

   BB-LING-400: the tool-pair repair used to live only on the KG-compression
   path, so a run with compression disabled had nothing balancing its array."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.codec.anthropic-body :as codec]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- assistant-calling [& ids]
  {:role "assistant"
   :content "calling"
   :tool_calls (mapv (fn [id] {:id id :type "function"
                               :function {:name "f" :arguments "{}"}}) ids)})

(defn- tool-result [id] {:role "tool" :tool_call_id id :content "ok"})

(defn- body [messages & {:keys [enable-cache] :or {enable-cache false}}]
  (codec/build-request-body {:model "claude-opus-5"
                             :enable-cache enable-cache
                             :messages messages}))

(defn- blocks-of [b] (mapcat :content (:messages b)))

(defn- ids-of [b block-type key]
  (->> (blocks-of b)
       (filter #(= block-type (:type %)))
       (map key)
       set))

;; =============================================================================
;; The boundary balances tool pairs regardless of the compression setting
;; =============================================================================

(deftest dangling-tool-call-is-closed-at-the-boundary
  (testing "an unanswered tool_call gets a synthetic tool_result, not a 400"
    (let [b (body [{:role "user" :content "go"} (assistant-calling "d1")])]
      (is (= #{"d1"} (ids-of b "tool_use" :id)))
      (is (= #{"d1"} (ids-of b "tool_result" :tool_use_id))))))

(deftest orphan-tool-result-is-dropped-at-the-boundary
  (testing "a tool_result answering no tool_use never reaches the wire"
    (let [b (body [{:role "user" :content "go"} (tool-result "ghost")])]
      (is (empty? (ids-of b "tool_result" :tool_use_id))))))

(deftest balanced-input-is-left-alone
  (testing "a well-formed exchange is not rewritten"
    (let [b (body [{:role "user" :content "go"}
                   (assistant-calling "t1")
                   (tool-result "t1")])]
      (is (= #{"t1"} (ids-of b "tool_use" :id)))
      (is (= #{"t1"} (ids-of b "tool_result" :tool_use_id)))
      (is (= 3 (count (:messages b)))))))

(deftest boundary-holds-with-caching-enabled
  (testing "the repair runs before cache breakpoints, not instead of them"
    (let [b (body [{:role "user" :content "go"} (assistant-calling "d1")]
                  :enable-cache true)]
      (is (= (ids-of b "tool_use" :id) (ids-of b "tool_result" :tool_use_id)))
      (is (<= (codec/cache-block-count b) 4)))))

(deftest string-keyed-history-still-builds
  (testing "a JSON-replayed (string-keyed) array produces the same body"
    (is (= (body [{:role "user" :content "go"}
                  {:role "assistant" :content "done"}])
           (body [{"role" "user" "content" "go"}
                  {"role" "assistant" "content" "done"}])))))

;; =============================================================================
;; Property: every built body is sendable
;; =============================================================================

(def ^:private gen-messy-conversation
  "Conversations that mix answered calls, dangling calls and orphan results —
   the shapes a turn cutoff or a dropped turn actually produces."
  (gen/let [n     (gen/choose 1 4)
            steps (gen/vector
                   (gen/one-of
                    [(gen/return [{:role "user" :content "go"}
                                  (assistant-calling "ok1")
                                  (tool-result "ok1")])
                     (gen/return [{:role "user" :content "go"}
                                  (assistant-calling "dangle1")])
                     (gen/return [{:role "user" :content "go"}
                                  (tool-result "orphan1")])
                     (gen/return [{:role "user" :content "plain"}
                                  {:role "assistant" :content "reply"}])])
                   n)]
    (vec (apply concat steps))))

(defspec every-built-body-is-sendable 50
  (prop/for-all [msgs gen-messy-conversation]
    (let [b (body msgs)]
      (and
       ;; every message carries a wire-admissible role
       (every? #(contains? #{"user" "assistant"} (:role %)) (:messages b))
       ;; every message carries content
       (every? #(seq (:content %)) (:messages b))
       ;; tool_use and tool_result ids agree exactly — no dangling, no orphan
       (= (ids-of b "tool_use" :id) (ids-of b "tool_result" :tool_use_id))))))
