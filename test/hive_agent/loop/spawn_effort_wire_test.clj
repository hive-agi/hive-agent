;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.spawn-effort-wire-test
  "A spawn that names an effort level yields, on every provider, a request
   body carrying that provider's field for the level. The level travels
   build-spawn-config -> the provider's request builder. No with-redefs: the
   Gemini OAuth rail is driven over an injected transport that captures the
   body it is handed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.gemini :as gemini-auth]
            [hive-agent.llm.anthropic]
            [hive-agent.llm.codec.anthropic-body :as acodec]
            [hive-agent.llm.codec.gemini :as gcodec]
            [hive-agent.llm.codec.responses :as rcodec]
            [hive-agent.llm.gemini :as gemini]
            [hive-agent.llm.openrouter]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.loop.spawn :as spawn]))

(defn- spawn-config
  "The loop config a spawn of MODEL/PROVIDER at EFFORT builds. ctx carries the
   routed model and provider (as the adapter's routed ctx does); opts carries
   the spawn's own :effort."
  [model provider effort]
  (spawn/build-spawn-config
   {:id "ling-1" :model model :provider provider :cwd "/tmp"}
   {:task "t" :effort effort}
   nil))

(deftest build-spawn-config-carries-the-effort
  (is (= :high (:effort (spawn-config "m" :anthropic :high))))
  (is (nil? (:effort (spawn-config "m" :anthropic nil))) "absent level leaves the key out")
  (testing "an unknown level is refused at the spawn boundary"
    (is (= :reasoning/invalid-effort
           (:error (ex-data (is (thrown? Exception (spawn-config "m" :anthropic :extreme)))))))))

(deftest anthropic-spawn-to-wire
  (let [cfg  (spawn-config "claude-opus-5-5" :anthropic :high)
        body (acodec/build-request-body
              {:model (:model cfg) :messages [{:role "user" :content "q"}]
               :reasoning (reasoning/resolve-for-wire :anthropic (:model cfg) cfg nil)})]
    (is (= {:effort "high"} (:output_config body)))))

(deftest responses-spawn-to-wire
  (let [cfg  (spawn-config "gpt-6-luna" :chatgpt :medium)
        body (rcodec/build-body
              {:model (:model cfg) :messages [{:role "user" :content "q"}]
               :reasoning (reasoning/resolve-for-wire :responses (:model cfg) cfg nil)}
              {})]
    (is (= {:summary "auto" :effort "medium"} (:reasoning body)))))

(deftest kimi-spawn-to-wire
  (let [cfg (spawn-config "kimi-for-coding" :kimi :high)
        out (reasoning/effort-projection :kimi (:model cfg) (:effort cfg))]
    (is (= {:reasoning_effort "high"} out))))

(deftest gemini-oauth-spawn-to-wire
  (testing "the OAuth rail's built body carries generationConfig.thinkingConfig"
    (let [captured (atom nil)
          provider (gemini/make-provider
                    {:access-fn (fn [] {:token "tok" :project-id "proj"
                                        :endpoint gemini-auth/default-endpoint})
                     :on-401    (fn [] nil)
                     :request   (fn [_headers body _stream? _opts]
                                  (reset! captured body)
                                  {:status 200
                                   :body "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"ok\"}]}}]}"})})]
      (binding [gemini/*env* (constantly nil)
                gemini/*stored-secret* (constantly nil)]
        (let [cfg (spawn-config "gemini-4-hydrogen" :gemini :high)]
          (proto/chat-completion provider
                                 (assoc cfg :messages [{:role "user" :content "q"}]))
          (is (= {:thinkingLevel "HIGH"}
                 (get-in @captured [:request :generationConfig :thinkingConfig]))))))))

(deftest gemini-shim-spawn-ignores-the-effort
  (testing "the API-key shim carries no effort field (ignored, logged once)"
    (is (nil? (reasoning/effort-projection :gemini-openai-shim "gemini-4-hydrogen" :high)))))
