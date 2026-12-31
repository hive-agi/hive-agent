;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.run-context-test
  "How full a run is can be told from what it recorded, by the run itself while
   it works, and is told to its ling once."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.config :as config]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.chat-point.datahike :as cpd]
            [hive-agent.loop.run-context :as run-context]
            [hive-agent.sixth-sense.time-limits :as limits]
            [hive-contracts.agent.ports :as agentic])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private opus {:model "claude-opus-5-6" :provider :anthropic})

(defn- answer [n] (cp/with-prompt-tokens {:role "assistant" :content "a"} n))

(defn- stored!
  "Run ID in STORE with MESSAGES from SEQ on."
  ([store id messages] (stored! store id messages 0 nil))
  ([store id messages seq parent]
   (cp/put-run! store (cond-> {:run/id id :run/task "t" :run/meta (assoc opus :agent-id "x")}
                        parent (assoc :run/parent parent)))
   (cp/append-messages! store id (cp/stamp seq 1 messages))
   id))

;; =============================================================================
;; Window
;; =============================================================================

(deftest every-window-names-its-source
  (let [table (edn/read-string (slurp (io/resource "hive_agent/models/windows.edn")))]
    (is (seq table))
    (doseq [{:keys [source providers models]} table]
      (is (str/starts-with? source "https://"))
      (is (every? keyword? providers))
      (is (every? pos-int? (vals models)) source))))

(deftest the-window-is-that-of-the-model-at-its-provider
  (is (= 1000000 (run-context/window opus)))
  (is (= 1000000 (run-context/window {:model "anthropic/claude-opus-5-6" :provider "claude"})))
  (is (= 200000 (run-context/window {:model "claude-haiku-4-5-20251001" :provider :anthropic})))
  (testing "a route that takes less than the API says so"
    (is (< (run-context/window {:model "gpt-6.2-sol" :provider :chatgpt})
           (run-context/window {:model "gpt-6.2-sol" :provider :openai}))))
  (testing "not known is nil, never a guess"
    (is (nil? (run-context/window {:model "no-such-model" :provider :anthropic})))
    (is (nil? (run-context/window {:model "claude-opus-5-6" :provider :groq})))
    (is (nil? (run-context/window {:model "gpt-6.2-sol"})) "its providers do not agree")
    (is (nil? (run-context/window {})))))

;; =============================================================================
;; Size
;; =============================================================================

(deftest the-size-is-the-last-count-and-what-came-after
  (is (nil? (run-context/size [])))
  (is (nil? (run-context/size [{:role "user" :content "t"} {:role "assistant" :content "a"}])))
  (let [base  (run-context/size [(answer 100) (answer 5000)])
        added (run-context/size [(answer 100) (answer 5000)
                                 {:role "tool" :content (apply str (repeat 4000 "x"))}])]
    (is (<= 5000 base 5010))
    (is (<= 1000 (- added base)) "at least a token for four characters"))
  (is (= {"size" "unknown" "window" 1000000 "share" "unknown"}
         (run-context/->wire (run-context/fullness opus nil)))))

(deftest a-stored-run-says-how-full-it-is
  (let [dir   (str (Files/createTempDirectory "run-context" (make-array FileAttribute 0)))
        disk  (cpd/open-store {:dir dir})]
    (doseq [[label store] {"memory" (cp/memory-store) "disk" disk}]
      (testing label
        (stored! store "r1" [{:role "user" :content "t"} (answer 700000)])
        (let [full (run-context/of-run store "r1")]
          (is (= "r1" (:run-id full)))
          (is (<= 700000 (:size full) 700010))
          (is (= 1000000 (:window full)))
          (is (<= 0.7 (:share full) 0.71)))
        (testing "a resumed run that has no answer of its own has the size of its parent"
          (stored! store "r2" [{:role "user" :content "go on"}] 2 {:run-id "r1" :seq 1 :turn 1})
          (is (<= 700000 (:size (run-context/of-run store "r2")) 700020)))
        (testing "a long answer, which the disk keeps in a file, keeps its count"
          (stored! store "r3" [(cp/with-prompt-tokens
                                {:role "assistant" :content (apply str (repeat 5000 "y"))} 1234)])
          (is (= 1234 (cp/prompt-tokens (:message (first (cp/run-messages store "r3")))))))
        (testing "a run recorded without a count is not known"
          (stored! store "r4" [{:role "assistant" :content "a"}])
          (is (= [nil nil] ((juxt :size :share) (run-context/of-run store "r4"))))
          (is (nil? (run-context/refuse-full! store {:run-id "r4"} opus 0.85))))
        (is (nil? (run-context/of-run store "none")))))))

;; =============================================================================
;; Refusal
;; =============================================================================

(defn- refusal [store resume target limit]
  (try (run-context/refuse-full! store resume target limit)
       (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest a-refusal-is-final-and-carries-its-facts
  (let [store (cp/memory-store)]
    (cp/put-run! store {:run/id "full" :run/meta (assoc opus :kanban-task-id "card-1")})
    (cp/append-messages! store "full" (cp/stamp 0 1 [(answer 100000) {:role "user" :content "u"} (answer 850000)]))
    (is (= {:error :run-context/full :final? true :retryable? false :run-id "full"
            :window 1000000 :limit 0.85 :kanban-task-id "card-1"}
           (select-keys (refusal store {:run-id "full"} opus 0.85)
                        [:error :final? :retryable? :run-id :window :limit :kanban-task-id])))
    (testing "at the limit, not only above it"
      (is (<= 0.85 (:share (refusal store {:run-id "full"} opus 0.85)))))
    (testing "the limit is the caller's"
      (is (nil? (refusal store {:run-id "full"} opus 0.9))))
    (testing "a branch from an earlier point is as large as it was there"
      (is (nil? (refusal store {:run-id "full" :at {:seq 1}} opus 0.85))))
    (testing "the window is that of the model it goes on with"
      (is (some? (refusal store {:run-id "full" :at {:seq 1}}
                          {:model "claude-haiku-4-5" :provider :anthropic} 0.5)))
      (is (some? (refusal store {:run-id "full"} {} 0.85)) "none named: the one it ran on"))
    (testing "an unknown run is left to the resume, which refuses it"
      (is (nil? (refusal store {:run-id "none"} opus 0.85))))))

(deftest the-limit-is-a-setting-with-a-default
  (is (= 0.6 (config/resolve-resume-max-context-share 0.6)))
  (doseq [bad [nil 0 -1 1.5 85 "0.5" true]]
    (is (= 0.85 (config/resolve-resume-max-context-share bad)) (pr-str bad))))

;; =============================================================================
;; The ling hears it once
;; =============================================================================

(defn- counting-provider
  "Answers each call with the next of COUNTS as its prompt tokens; the messages
   of each request go to SEEN."
  [seen counts]
  (let [left (atom counts)]
    (reify proto/ILLMProvider
      (chat-completion [_ params]
        (swap! seen conj (:messages params))
        (let [n (ffirst (swap-vals! left rest))]
          {:role "assistant" :content "ok" :usage {:prompt_tokens n :completion_tokens 1}}))
      (chat-completion-stream [_ _] nil))))

(defn- notices [messages]
  (filter #(str/starts-with? (str (:content %)) "[CONTEXT]") messages))

(deftest a-ling-is-told-once-in-a-run-and-its-continuations
  (let [store (cp/memory-store)
        seen  (atom [])
        calls (fn [counts opts]
                (let [f (bb-provider/provider->llm-fn (counting-provider seen counts) opus nil opts)]
                  (reset! seen [])
                  (dotimes [i (count counts)] (f nil {:task "t" :turn i}))
                  (mapv (comp count notices) @seen)))]
    (stored! store "r1" [])
    (is (= [0 0 1 1] (calls [500000 710000 720000 730000]
                            {:on-history (cp/recorder store "r1" {})})))
    (testing "it says how full the run is and what to do"
      (let [text (:content (first (notices (last @seen))))]
        (doseq [part ["710," "1,000,000" "workspace" "report" "hand"]]
          (is (str/includes? text part) part))))
    (testing "a resume does not repeat it"
      (is (= [1 1] (calls [740000 750000]
                          {:seed-history (:history (cp/seed store {:run-id "r1"}))}))))
    (testing "a run whose window is not known hears nothing"
      (let [f (bb-provider/provider->llm-fn (counting-provider seen [990000 990000]) {:model "no-such-model"})]
        (reset! seen [])
        (dotimes [i 2] (f nil {:task "t" :turn i}))
        (is (= [0 0] (mapv (comp count notices) @seen)))))))

(deftest a-string-keyed-message-is-read-like-any-other
  (let [text (fn [m] (str (or (:content m) (get m "content"))))
        tool-msg {:role "tool" :tool_call_id "t1" :content "x"}]
    (testing "a notice in a string-keyed message is honoured, never repeated"
      (let [h [{"role" "user" "content" "[CONTEXT] already told"}
               (answer 710000)
               tool-msg]]
        (is (= 1 (count (filter #(str/starts-with? (text %) "[CONTEXT]")
                                (run-context/with-notice opus h))))))
      (let [h [{"role" "user" "content" "[CONTEXT_WINDOW] already told"}
               tool-msg]]
        (is (= 1 (count (filter #(str/starts-with? (text %) "[CONTEXT_WINDOW]")
                                (run-context/with-notice {:model "no-such-model"} h)))))))
    (testing "a shortened handover wire omits the content of a string-keyed tool result"
      (let [big (apply str (repeat 200000 "x"))
            counted (apply str (repeat 400000 "y"))
            h [(answer 850000)
               {:role "tool" :tool_call_id "t1" :content counted}
               {"role" "tool" "tool_call_id" "t2" "content" big}]
            plan (run-context/handover-request opus h)]
        (is (some? (:send plan)) "the shortened wire fits")
        (is (some #(= run-context/omitted-text (:content %)) (:send plan))
            "a tool result's content is omitted on the wire, string keys too")
        (is (= 2 (count (filter #(= run-context/omitted-text (:content %)) (:send plan)))))
        (is (= big (get (nth (:recorded plan) 2) "content"))
            "the recorded history is untouched")))))

;; =============================================================================
;; The pulse
;; =============================================================================

(deftest a-full-running-ling-hands-over-in-one-tool-less-call
  (doseq [[label prompt-count result-size] [["at 85%" 850000 1]
                                           ["one tool result jumps past the window" 690000 900000]]]
    (testing label
      (let [seen (atom [])
            store (cp/memory-store)
            tools (atom 0)
            shouts (atom [])
            call {:id "t1" :type "function" :function {:name "work" :arguments "{}"}}
            provider (reify proto/ILLMProvider
                       (chat-completion [_ params]
                         (swap! seen conj (:messages params))
                         (if (= 1 (count @seen))
                           {:role "assistant" :content "working" :tool_calls [call]
                            :usage {:prompt_tokens prompt-count :completion_tokens 1}}
                           {:role "assistant" :content "handover report" :tool_calls [(assoc call :id "t2")]
                            :usage {:prompt_tokens 1000 :completion_tokens 1}}))
                       (chat-completion-stream [_ _] nil))
            f (bb-provider/provider->llm-fn
               provider opus
               (fn [calls]
                 (swap! tools inc)
                 [{:role "tool" :tool_call_id (:id (first calls))
                   :content (apply str (repeat result-size "x"))}]))
            ling ((bba/make-bb-loop-factory {}) (str "rc-" (random-uuid))
                  (merge opus {:task "t" :llm-fn f :max-turns 3 :parent-id "parent" :chat-point-store store
                               :shout-fn (fn [& args] (swap! shouts conj args))}))]
        (agentic/start! ling {})
        (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
          (is (:context-budget? result))
          (is (true? (get-in result [:handover :fresh-ling?])))
          (is (nil? (get-in result [:handover :resume])))
          (is (str/includes? (str (:result result)) "handover report"))
          (is (= 2 (count @seen)))
          (is (= 1 @tools))
          (is (some #(str/includes? (str (:content %)) "[CONTEXT_BUDGET]") (second @seen)))
          (is (not-any? #(= result-size (count (str (:content %))))
                        (when (> result-size 1) (second @seen))))
          (is (= 2 (:turns result)))
          (is (false? (get-in result [:chat-point :resumable?])))
          (is (some #(= result-size (count (str (get-in % [:message :content]))))
                    (filter #(= "tool" (get-in % [:message :role]))
                            (cp/run-messages store (get-in result [:chat-point :run-id])))))
          (is (= [[:truncated "parent"]]
                 (for [[_ event {:keys [termination parent-id]}] @shouts
                       :when (= :context-budget termination)]
                   [event parent-id]))))))))

(deftest context-bounds-use-the-existing-measure
  (is (= [:unknown :ok :warn :warn :handover :handover]
         (mapv #(run-context/level (run-context/fullness opus %))
               [nil 699999 700000 849999 850000 1010000])))
  (let [history [(answer 999999)]
        plan (run-context/handover-request opus history)]
    (is (nil? (:send plan)) "do not call a model when there is no room for the report")
    (is (= history (pop (:recorded plan))))))

(deftest a-working-ling-shows-how-full-it-is-in-the-pulse
  (let [store  (cp/memory-store)
        id     (str "rc-" (random-uuid))
        row    (fn [entry] (get (first (limits/with-limits [{"agent" id}] {id entry} 0)) "context"))
        during (promise)
        provider (reify proto/ILLMProvider
                   (chat-completion [_ _]
                     (let [entry (ledger/lookup id)]
                       (deliver during [entry (row entry)]))
                     {:role "assistant" :content "done" :usage {:prompt_tokens 600000 :completion_tokens 1}})
                   (chat-completion-stream [_ _] nil))]
    (stored! store "r1" [{:role "user" :content "t"} (answer 500000)])
    (let [ling ((bba/make-bb-loop-factory {:provider provider})
                id (merge opus {:task "go on" :chat-point-store store :resume {:run-id "r1"}
                                :shout-fn (fn [& _])}))]
      (agentic/start! ling {})
      (agentic/collect-response! ling {:timeout-ms 60000})
      (let [[entry before] (deref during 60000 nil)]
        (testing "before its first answer, what it was resumed with"
          (is (<= 500000 (get before "size" 0) 501000))
          (is (= [1000000 0.5] ((juxt #(get % "window") #(get % "share")) before))))
        (testing "after it, what the provider counted"
          (is (<= 600000 (get (row entry) "size") 600010)))))))
