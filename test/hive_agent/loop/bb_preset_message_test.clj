(ns hive-agent.loop.bb-preset-message-test
  "The spawn's preset reaches a bb-ling's model as the system message: sent
   first on a fresh run, absent when there is no preset, and never repeated
   on a resumed run, whose recorded history already carries it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.config :as config]
            [hive-agent.context.core :as context]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bb-agentic]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.chat-point :as cp]
            [hive-contracts.agent.ports :as ports]))

(def ^:private preset
  "# Ling\n\nUse `mcp__hive__memory` to report. Never create kanban cards.\n")

(def ^:private tools
  [{:type "function" :function {:name "memory" :parameters {}}}
   {:type "function" :function {:name "bash" :parameters {}}}])

(deftest preset-system-message-is-the-sanitized-preset-plus-the-tool-list
  (let [m (context/preset-system-message {:preset-content preset
                                          :cwd            "/w"
                                          :tool-names     ["memory" "bash"]})]
    (is (= "system" (:role m)))
    (is (str/starts-with? (:content m) "# Ling"))
    (is (str/includes? (:content m) "Never create kanban cards."))
    (is (str/includes? (:content m) "Use `memory` to report.") "MCP prefixes are stripped")
    (is (not (str/includes? (:content m) "mcp__hive__memory")))
    (is (str/includes? (:content m) "Your working directory is: /w"))
    (is (str/includes? (:content m) "Your tools are: bash, memory"))
    (is (not (str/includes? (:content m) "Produce File Changes"))
        "the worker-only file_write instructions are not added to a role preset"))
  (testing "the closing line names no prefix the sanitizer already stripped"
    (let [m (context/preset-system-message {:preset-content preset :cwd "/w" :tool-names ["memory"]})]
      (is (str/includes? (:content m) "Ignore any other tool names mentioned elsewhere"))
      (is (not (str/includes? (:content m) "mcp__")) "no mcp__ prefix anywhere in the sent text")))
  (testing "build-context keeps its closing line, prefixes named"
    (is (str/includes? (:content (first (context/build-context {:task "t" :preset-content preset
                                                                :tool-names ["bash"]})))
                       "(like mcp__hive__*, mcp__clojure-mcp-emacs__*, etc.) mentioned elsewhere")))
  (testing "no preset, no system message"
    (is (nil? (context/preset-system-message {:preset-content nil :cwd "/w" :tool-names ["bash"]})))
    (is (nil? (context/preset-system-message {:preset-content "  \n" :cwd "/w"}))))
  (testing "the same spawn renders the same bytes, so the prefix stays cached"
    (is (= (context/preset-system-message {:preset-content preset :cwd "/w" :tool-names ["bash" "memory"]})
           (context/preset-system-message {:preset-content preset :cwd "/w" :tool-names ["memory" "bash"]})))))

(deftest initial-messages-with-and-without-a-preset
  (let [sys {:role "system" :content "P"}]
    (is (= [sys {:role "user" :content "do it"}] (bb-provider/initial-messages "do it" sys)))
    (is (= [{:role "user" :content "do it"}] (bb-provider/initial-messages "do it" nil)))
    (is (= [{:role "user" :content "do it"}] (bb-provider/initial-messages "do it"))
        "the one-arity form is unchanged")
    (is (= [{:role "user" :content "do it"}]
           (bb-provider/initial-messages "do it" {:role "system" :content " "}))
        "a blank system message is never sent")))

(deftest a-resumed-run-starts-from-its-recorded-history-alone
  (let [sys  {:role "system" :content "P"}
        seed [sys {:role "user" :content "t"} {:role "assistant" :content "half done"}
              {:role "user" :content "[RESUMED] go on"}]]
    (is (= seed (bb-provider/start-history seed "t" sys)) "no second preset")
    (is (= [sys {:role "user" :content "t"}] (bb-provider/start-history nil "t" sys)))
    (is (= [sys {:role "user" :content "t"}] (bb-provider/start-history [] "t" sys)))))

(defn- sent-messages
  "The :messages of every request an llm-fn built from `opts` sends over
   `calls` turns, against an echo provider that ends each turn in text."
  [opts calls]
  (let [llm-fn (bb-provider/provider->llm-fn (bb-provider/->echo) {:model "m"} nil opts)]
    (vec (for [turn (range calls)]
           (-> (llm-fn {} {:task "the task" :turn turn})
               meta ::bb-provider/request :messages)))))

(deftest the-provider-request-carries-the-preset-once
  (let [sys {:role "system" :content "P"}]
    (testing "fresh run with a preset: system first, then the task, on every call, once"
      (let [[first-call second-call] (sent-messages {:system-message sys} 2)]
        (is (= [sys {:role "user" :content "the task"}] first-call))
        (is (= sys (first second-call)))
        (is (= 1 (count (filter #(= "system" (:role %)) second-call))))))
    (testing "fresh run without a preset: no system message at all"
      (let [[first-call] (sent-messages {} 1)]
        (is (= [{:role "user" :content "the task"}] first-call))))
    (testing "resumed run: the recorded history, the preset not added again"
      (let [seed [sys {:role "user" :content "the task"}
                  {:role "assistant" :content "stopped"}
                  {:role "user" :content "[RESUMED] go on"}]
            [first-call] (sent-messages {:system-message sys :seed-history seed} 1)]
        (is (= seed first-call))
        (is (= 1 (count (filter #(= "system" (:role %)) first-call))))))
    (testing "the system message is not leaked into the provider params"
      (let [llm-fn (bb-provider/provider->llm-fn (bb-provider/->echo) {:model "m"} nil
                                                 {:system-message sys})
            req    (-> (llm-fn {} {:task "t" :turn 0}) meta ::bb-provider/request)]
        (is (not (contains? req :system-message)))))))

;; =============================================================================
;; The wiring: make-bb-loop-factory -> build-llm-fn -> the first request
;; =============================================================================

(defrecord CapturingProvider [script calls]
  proto/ILLMProvider
  (chat-completion [_ params]
    (swap! calls conj (:messages params))
    (let [[head & tail] @script]
      (reset! script (vec tail))
      (or head {:role "assistant" :content "done"})))
  (chat-completion-stream [_ _] (throw (ex-info "no streaming" {}))))

(defn- capturing [script] (->CapturingProvider (atom (vec script)) (atom [])))

(defn- run-loop!
  "Run a bb loop built by make-bb-loop-factory on `provider` with spawn
   config `cfg` merged over a quiet one-turn default; answers the result."
  [provider ling-id cfg]
  (let [lp ((bb-agentic/make-bb-loop-factory {:provider provider})
            ling-id
            (merge {:task "the task" :max-turns 2 :chat-points? false
                    :shout-fn (fn [& _]) :turn-end-gate nil :stall-ms 0 :inbox-consumer nil}
                   cfg))]
    (ports/start! lp {})
    (ports/collect-response! lp {:timeout-ms 20000})))

(defn- system-messages [messages] (filterv #(= "system" (:role %)) messages))

(deftest a-spawn-with-a-preset-sends-it-first-through-the-real-factory
  (let [p (capturing [{:content "done"}])
        _ (run-loop! p "ling-preset-wire" {:preset-content preset :cwd "/w" :send-presets? true})
        [first-msg second-msg :as sent] (first @(:calls p))]
    (is (= "system" (:role first-msg)) "the first message of the first request is the preset")
    (is (str/starts-with? (str (:content first-msg)) "# Ling"))
    (is (str/includes? (str (:content first-msg)) "Never create kanban cards."))
    (is (= 1 (count (system-messages sent))) "exactly one system message")
    (is (= {:role "user" :content "the task"} second-msg) "the task follows the preset")))

(defn- first-request
  "The :messages of the first request a factory-built loop sends for `cfg`."
  [ling-id cfg]
  (let [p (capturing [{:content "done"}])]
    (run-loop! p ling-id cfg)
    (first @(:calls p))))

(deftest the-rollout-switch-gates-the-preset
  ;; These cases are about the PRESET switch, so the tool primer (on by
  ;; default, hive-agent.context.primer) is switched off for them.
  (let [no-primer {:cwd "/w" :tool-primer false}
        bare (first-request "ling-switch-bare" no-primer)]
    (testing "off by default: a spawn with a preset sends what a spawn without one sends"
      (with-redefs [config/resolve-send-presets (constantly false)]
        (is (false? (bb-agentic/send-presets? {})))
        (is (= bare (first-request "ling-switch-off" (assoc no-primer :preset-content preset))))
        (is (empty? (system-messages bare)))))
    (testing "on through config: the preset is the first message"
      (with-redefs [config/resolve-send-presets (constantly true)]
        (let [sent (first-request "ling-switch-on" (assoc no-primer :preset-content preset))]
          (is (= "system" (:role (first sent))))
          (is (= (rest sent) bare) "everything after the preset is unchanged"))))
    (testing "a spawn's own :send-presets? wins over the config value"
      (with-redefs [config/resolve-send-presets (constantly true)]
        (is (false? (bb-agentic/send-presets? {:send-presets? false})))
        (is (= bare (first-request "ling-switch-opt-off"
                                   (assoc no-primer :preset-content preset :send-presets? false)))))
      (with-redefs [config/resolve-send-presets (constantly false)]
        (is (true? (bb-agentic/send-presets? {:send-presets? true})))))
    (testing "with no config.edn and no env var the resolver answers false"
      (is (false? (config/resolve-send-presets))))
    (testing "the tool primer is on by default: a spawn with no preset still starts with it"
      (with-redefs [config/resolve-send-presets (constantly false)]
        (let [sent (first-request "ling-primer-default" {:cwd "/w"})]
          (is (= "system" (:role (first sent))))
          (is (str/includes? (:content (first sent)) "Hive tool primer"))
          (is (= (rest sent) bare) "the primer is the only addition"))))))

(deftest a-preset-over-the-bound-is-cut-with-a-marker
  (testing "cap-preset-text"
    (is (= "abc" (context/cap-preset-text "abc" 3)) "a text that fits is unchanged")
    (is (= "abcdef" (context/cap-preset-text "abcdef" 0)) "0 is no cap")
    (is (= "abcdef" (context/cap-preset-text "abcdef" nil)) "nil is no cap")
    (let [cut (context/cap-preset-text "abcdef" 4)]
      (is (str/starts-with? cut "abcd\n\n[PRESET CUT: 4 of 6 characters sent"))
      (is (str/includes? cut "[:services :agent :preset-max-chars]"))
      (is (not (str/includes? cut "ef"))))
    (is (str/starts-with? (context/cap-preset-text "ab\uD83D\uDE00cd" 3) "ab\n\n[PRESET CUT: 2 of 6")
        "a surrogate pair is never split"))
  (testing "preset-system-message cuts the preset, never the tool list"
    (let [m (context/preset-system-message {:preset-content (str "# Ling\n" (apply str (repeat 500 "x")))
                                            :cwd "/w" :tool-names ["bash"] :max-chars 100})]
      (is (str/includes? (:content m) "[PRESET CUT: 100 of 507 characters sent"))
      (is (str/includes? (:content m) "Your tools are: bash"))
      (is (= {:preset-chars 507 :cut? true :chars (count (:content m))} (meta m)))))
  (testing "the default bound passes a lean preset set whole"
    (is (= 32000 context/default-preset-max-chars))
    (let [m (context/preset-system-message {:preset-content (apply str (repeat 29200 "y"))})]
      (is (false? (:cut? (meta m))))
      (is (not (str/includes? (:content m) "PRESET CUT")))))
  (testing "through the real factory, with the spawn's own bound"
    (let [sent (first-request "ling-preset-cut"
                              {:preset-content (str "# Ling\n" (apply str (repeat 500 "x")))
                               :cwd "/w" :send-presets? true :preset-max-chars 50})]
      (is (str/includes? (:content (first sent)) "[PRESET CUT: 50 of 507 characters sent"))
      (is (= {:role "user" :content "the task"} (second sent)))))
  (testing "the size line a spawn logs"
    (let [m (context/preset-system-message {:preset-content preset :cwd "/w" :max-chars 0})]
      (is (= {:agent-id "a" :presets ["ling" "saa"] :chars (count (:content m))
              :preset-chars (:preset-chars (meta m)) :max-chars 0 :cut? false}
             (bb-agentic/preset-size-line {:agent-id "a" :presets ["ling" "saa"] :preset-max-chars 0} m))))))

(deftest a-recorded-preset-run-resumes-with-the-preset-once
  (let [store (cp/memory-store)
        tc    (fn [id] {:tool_calls [{:id id :type "function"
                                       :function {:name "nope" :arguments "{}"}}]})
        r1    (run-loop! (bb-provider/->echo [(tc "c1") (tc "c2") {:content "half done"}])
                         "ling-preset-cp"
                         {:preset-content preset :cwd "/w" :chat-points? true :send-presets? true
                          :chat-point-store store :turn-budget {:initial 2}})
        rid   (get-in r1 [:chat-point :run-id])
        hist  (cp/history store rid)]
    (testing "the recorder writes the preset as the run's first message"
      (is (some? rid))
      (is (= "system" (:role (first hist))))
      (is (str/starts-with? (str (:content (first hist))) "# Ling"))
      (is (= 1 (count (system-messages hist)))))
    (let [p    (capturing [{:content "finished"}])
          _    (run-loop! p "ling-preset-cp-2"
                          {:preset-content preset :cwd "/w" :chat-points? true :send-presets? true
                           :chat-point-store store :turn-budget {:initial 4}
                           :resume {:run-id rid :reason "lease ran out"}})
          seen (first @(:calls p))]
      (testing "the resumed run's first request carries the recorded preset exactly once"
        (is (= "system" (:role (first seen))))
        (is (= (first hist) (first seen)) "the same bytes the parent recorded")
        (is (= 1 (count (system-messages seen))))
        (is (re-find #"\[RESUMED\]" (str (:content (peek seen)))))))))

(deftest spawn-system-message-reads-the-spawn-config
  (let [m (bb-agentic/spawn-system-message {:preset-content preset :cwd "/w"} tools)]
    (is (= "system" (:role m)))
    (is (str/includes? (:content m) "Your tools are: bash, memory")))
  (is (nil? (bb-agentic/spawn-system-message {:cwd "/w"} tools))
      "a spawn with no preset sends no system message"))
