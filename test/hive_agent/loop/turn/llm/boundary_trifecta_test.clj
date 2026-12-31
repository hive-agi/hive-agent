(ns hive-agent.loop.turn.llm.boundary-trifecta-test
  "Trifecta for `boundary/build-request`, plus the regression witness that the
   loop's agent id reaches the provider.

   Why it matters (measured 2026-10-07 on the ChatGPT OAuth wire): the codex
   backend caches a prompt prefix only under a `prompt_cache_key`, which the
   ChatGPT provider derives from the request's :agent-id. The loop dropped the
   agent id at this boundary, so every luna request was billed in full."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.turn.llm :as llm]
            [hive-agent.loop.turn.llm.boundary :as boundary]))

;; =============================================================================
;; build-request: golden + property + mutation
;; =============================================================================

(def msgs [{:role "user" :content "hi"}])
(def tools [{:type "function" :function {:name "bash"}}])

(def ^:private original-build boundary/build-request)

(defn- drops-agent-id
  "The pre-2026-10-07 boundary: the agent id never reaches the request."
  [messages model tool-schemas provider api-key agent-id]
  (dissoc (original-build messages model tool-schemas provider api-key agent-id) :agent-id))

(defn- keeps-nil-fields
  "Sends nil :provider / :api-key instead of letting the router resolve them."
  [messages model tool-schemas provider api-key agent-id]
  (assoc (original-build messages model tool-schemas provider api-key agent-id)
         :provider provider :api-key api-key))

(defn- request-ok?
  "Messages and model kept; :agent-id present exactly when an id is given, as a
   string; nil optional fields absent."
  [[messages model tool-schemas provider api-key agent-id]]
  (let [req (boundary/build-request messages model tool-schemas provider api-key agent-id)]
    (and (= messages (:messages req))
         (= model (:model req))
         (= (some-> agent-id str) (:agent-id req))
         (= (some? agent-id) (contains? req :agent-id))
         (= (some? provider) (contains? req :provider))
         (= (some? api-key) (contains? req :api-key))
         (= (some? tool-schemas) (contains? req :tools)))))

(def gen-request-args
  (gen/let [model    (gen/elements ["chatgpt:gpt-6-luna" "claude-sonnet-5-5" "venice:qwen3"])
            tools?   gen/boolean
            provider (gen/elements [nil :chatgpt :venice])
            api-key  (gen/elements [nil "k"])
            agent-id (gen/one-of [(gen/return nil) gen/string-alphanumeric
                                  (gen/fmap keyword gen/string-alphanumeric)])]
    [msgs model (when tools? tools) provider api-key agent-id]))

(deftrifecta build-request
  hive-agent.loop.turn.llm.boundary/build-request
  {:golden-path "test/golden/loop/boundary-build-request.edn"
   :apply?      true
   :cases       {:keyed     [msgs "chatgpt:gpt-6-luna" tools nil nil "ling-42"]
                 :unkeyed   [msgs "chatgpt:gpt-6-luna" tools nil nil nil]
                 :pinned    [msgs "venice:qwen3" nil :venice "k" "ling-42"]}
   :gen         gen-request-args
   :pred        map?
   :num-tests   200
   :mutations   [["drops the agent id"   drops-agent-id]
                 ["keeps nil fields"     keeps-nil-fields]]})

(defspec build-request-carries-agent-id-only-when-given 200
  (prop/for-all [args gen-request-args]
    (request-ok? args)))

;; =============================================================================
;; Regression witness: the loop hands its agent id to the provider
;; =============================================================================

(defrecord RecordingRouter [seen]
  proto/ILLMProvider
  (chat-completion [_ params]
    (swap! seen conj params)
    {:role "assistant" :content "ok"})
  (chat-completion-stream [_ _] nil))

(deftest run-model-sends-the-agent-id-to-the-provider
  (let [seen   (atom [])
        router (->RecordingRouter seen)
        out    (llm/run-model router "chatgpt:gpt-6-luna" {:agent-id "ling-7" :turn 1}
                              {:messages msgs})]
    (is (= :model/ok (:adt/variant out)))
    (is (= ["ling-7"] (map :agent-id @seen)))
    (testing "without an agent id nothing is keyed"
      (reset! seen [])
      (llm/run-model router "chatgpt:gpt-6-luna" {:turn 1} {:messages msgs})
      (is (= [false] (map #(contains? % :agent-id) @seen))))))
