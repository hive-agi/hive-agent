(ns hive-agent.llm.wire-test
  "Invariant: `build-request` is TOTAL — every input yields either a body that
   conforms to `schema/AnthropicBody` or a typed err Result. It never throws,
   and it never returns a body the provider would reject."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.schema :as schema]
            [hive-agent.llm.wire :as wire]
            [hive-dsl.result :as r]
            [hive-dsl.result.taxonomy :as tax]
            [malli.core :as m]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- params [messages & {:keys [enable-cache tools] :or {enable-cache false}}]
  (cond-> {:model "claude-opus-5" :enable-cache enable-cache :messages messages}
    tools (assoc :tools tools)))

(defn- assistant-calling [& ids]
  {:role "assistant" :content "calling"
   :tool_calls (mapv (fn [id] {:id id :type "function"
                               :function {:name "f" :arguments "{}"}}) ids)})

;; =============================================================================
;; Happy path
;; =============================================================================

(deftest ok-carries-a-conforming-body
  (testing "a well-formed exchange yields ok + a conforming body"
    (let [res (wire/build-request (params [{:role "user" :content "go"}
                                           (assistant-calling "t1")
                                           {:role "tool" :tool_call_id "t1" :content "ok"}]))]
      (is (r/ok? res))
      (is (m/validate schema/AnthropicBody (:ok res))))))

(deftest ok-with-caching-and-tools
  (testing "cache markers and tool definitions still conform"
    (let [res (wire/build-request
               (params [{:role "user" :content [{:type "text" :text "a"}]}
                        {:role "assistant" :content "b"}
                        {:role "user" :content [{:type "text" :text "c"}]}
                        {:role "assistant" :content "d"}]
                       :enable-cache true
                       :tools [{:type "function"
                                :function {:name "t" :description "d" :parameters {}}}]))]
      (is (r/ok? res))
      (is (m/validate schema/AnthropicBody (:ok res))
          (pr-str (m/explain schema/AnthropicBody (:ok res)))))))

;; =============================================================================
;; Typed refusals — the throws become categories
;; =============================================================================

(deftest unroutable-role-is-a-typed-err
  (let [res (wire/build-request (params [{:role "user" :content "hi"}
                                         {:role "developer" :content "x"}]))]
    (is (r/err? res))
    (is (= :llm.wire/unroutable-role (:error res)))
    (testing "the err keeps the offending index and role for the operator"
      (is (= 1 (:index res)))
      (is (= "developer" (:role res))))))

(deftest empty-messages-is-a-typed-err
  (let [res (wire/build-request (params [{:role "user" :content ""}]))]
    (is (r/err? res))
    (is (= :llm.wire/empty-messages (:error res)))))

(deftest every-category-is-registered
  (testing "the boundary's categories are known to the hive-dsl taxonomy"
    (doseq [c wire/error-categories]
      (is (tax/known-error? c) (str c " is not registered")))))

;; =============================================================================
;; validate-body as a standalone gate
;; =============================================================================

(deftest validate-body-gates-a-hand-built-body
  (testing "a body with an empty content vector is refused with an explanation"
    (let [res (wire/validate-body {:model "m" :max_tokens 10
                                   :messages [{:role "user" :content []}]})]
      (is (r/err? res))
      (is (= :llm.wire/schema-violation (:error res)))
      (is (some? (:explanation res)))))

  (testing "a body carrying a non-wire role is refused"
    (is (r/err? (wire/validate-body
                 {:model "m" :max_tokens 10
                  :messages [{:role "system" :content [{:type "text" :text "x"}]}]}))))

  (testing "a conforming body passes through as ok"
    (let [body {:model "m" :max_tokens 10
                :messages [{:role "user" :content [{:type "text" :text "x"}]}]}]
      (is (= (r/ok body) (wire/validate-body body))))))

;; =============================================================================
;; Totality
;; =============================================================================

(def ^:private gen-role
  (gen/elements ["user" "assistant" "system" "tool" "developer" "" "USER"]))

(def ^:private gen-content
  (gen/elements ["go" "" "   " "result"]))

(def ^:private gen-loose-message
  (gen/let [role     gen-role
            content  gen-content
            calls?   gen/boolean
            answered gen/boolean]
    (cond-> {:role role :content content}
      calls? (assoc :tool_calls [{:id "c1" :type "function"
                                  :function {:name "f" :arguments "{}"}}])
      (= "tool" role) (assoc :tool_call_id (if answered "c1" "ghost")))))

(defspec build-request-is-total 150
  (prop/for-all [msgs (gen/vector gen-loose-message 0 6)]
    (let [res (wire/build-request (params msgs))]
      (if (r/ok? res)
        (m/validate schema/AnthropicBody (:ok res))
        (contains? wire/error-categories (:error res))))))
