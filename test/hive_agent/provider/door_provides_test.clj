(ns hive-agent.provider.door-provides-test
  "an earlier bug report (feedback 2026-12-15 item 1): the :hive-agent
   door declares every subscription it runs. Host-free: reads only
   hive-agent's registration value and its META-INF manifest."
  (:require [clojure.edn]
            [clojure.java.io]
            [clojure.test :refer [deftest is]]
            [hive-agent.provider.wave :as pwave]))

(deftest the-door-declares-every-subscription-it-runs
  ;; Feedback 2026-12-15 item 1: the backend runs Codex but declared that it
  ;; serves Claude and OpenRouter only. Both the runtime registration and the
  ;; static META-INF summary name codex, chatgpt, google/agy and kimi.
  (let [runtime (:provides (pwave/headless-registration nil))
        manifest (-> (clojure.java.io/resource "META-INF/hive-addons/hive-agent.edn")
                     slurp clojure.edn/read-string
                     (get-in [:addon/headless-backend :provides]))]
    (doseq [p [:codex :chatgpt :openai :google :agy :kimi :claude :anthropic :openrouter :venice]]
      (is (contains? runtime p) (str p " registered"))
      (is (contains? manifest p) (str p " in the manifest summary")))
    (is (every? runtime manifest) "the manifest never claims more than the door serves")))
