(ns hive-agent.loop.bb-agentic-phase-test
  "A stalled run says where it is stuck. The :blocked shout names the run's
   phase: :llm while the provider call holds the turn, :tools (with the tool
   names) while a tool batch does. A turn's tool results are recorded as soon
   as the batch ends, once, so a hung next LLM call never reads as a hung
   tool in the transcript. Collaborators are injected: a stub ILLMProvider
   behind bb-provider/provider->llm-fn, a stub tool executor, the loop's
   :shout-fn."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.events.bridge :as loop-events]
            [hive-agent.sixth-sense.core :as sense]))

(def ^:private bash-call
  {:role "assistant"
   :tool_calls [{:id "t-1" :type "function" :function {:name "bash" :arguments "{}"}}]})

(defn- provider
  "Answers a bash call first; every later call waits on `gate` (a provider
   that accepted the request and does not answer), then finishes."
  [gate]
  (let [calls (atom 0)]
    (reify proto/ILLMProvider
      (chat-completion [_ _]
        (if (= 1 (swap! calls inc))
          bash-call
          (do (deref gate 5000 nil)
              {:role "assistant" :content "done" :finish_reason "stop"})))
      (chat-completion-stream [_ _] (throw (ex-info "no streaming" {}))))))

(defn- executor
  "A tool executor answering every call \"ok\" once `block` returns."
  [block]
  (fn [calls]
    (block)
    (mapv (fn [c] {:role "tool" :tool_call_id (:id c) :content "ok"}) calls)))

(defn- llm-fn [gate block]
  (bb-provider/provider->llm-fn
   (provider gate)
   {:model "claude-opus-5-5" :provider :anthropic}
   (executor block)
   {:agent-id "ling-ph" :llm-deadline-ms 0}))

(defn- start! [shouts llm-fn]
  (doto (bba/make-bb-agentic-loop
         {:agent-id "ling-ph" :project-id "proj" :parent-id "coord-1"
          :task "do the thing" :llm-fn llm-fn :chat-points? false
          :max-turns 5 :stall-ms 100
          :shout-fn (fn [a e d] (swap! shouts conj [a e d]) nil)})
    (agentic/start! {})))

(defn- await-blocked
  "The first :blocked shout's data, waiting up to 3 s; nil when none came."
  [shouts]
  (loop [n 0]
    (if-let [[_ _ d] (first (filter #(= :blocked (second %)) @shouts))]
      d
      (when (< n 300) (Thread/sleep 10) (recur (inc n))))))

(defn- tool-rows [entries]
  (filterv #(= :tool (:role %)) entries))

(deftest a-hung-llm-call-is-blocked-in-the-llm-phase-with-the-tool-rows-recorded
  (let [shouts  (atom [])
        entries (atom [])
        gate    (promise)]
    ;; The redef is process-wide: keep only this run's rows, so a straggler
    ;; thread of another test's loop cannot add one.
    (with-redefs [loop-events/transcript-entry-recorded!
                  #(when (= "ling-ph" (:agent-id %)) (swap! entries conj %))]
      (let [lp      (start! shouts (llm-fn gate (fn [] nil)))
            blocked (await-blocked shouts)
            rows    (tool-rows @entries)]
        (deliver gate :go)
        (let [result (agentic/collect-response! lp {:timeout-ms 5000})]
          (testing "the :blocked shout names the LLM call that holds the turn"
            (is (= :llm (:phase blocked)) (pr-str blocked))
            (is (= :anthropic (:provider blocked)))
            (is (= "claude-opus-5-5" (:model blocked)))
            (is (= 2 (:turn blocked)))
            (is (re-find #"in the LLM call" (str (:message blocked)))))
          (testing "the previous turn's tool rows were recorded before the hang"
            (is (= [{:tool-call-id "t-1" :tool-name "bash" :ok? true}]
                   (mapv #(select-keys % [:tool-call-id :tool-name :ok?]) rows))))
          (testing "in order, and only once though the next request carries them again"
            (is (= :outcome/completed (:outcome-variant result)))
            (is (= [:user :assistant :tool :assistant] (mapv :role @entries))
                (pr-str (mapv :role @entries)))))))))

(deftest a-hung-tool-batch-is-blocked-in-the-tools-phase
  (let [shouts  (atom [])
        gate    (promise)
        lp      (start! shouts (llm-fn (doto (promise) (deliver :go))
                                       #(deref gate 5000 nil)))
        blocked (await-blocked shouts)]
    (deliver gate :go)
    (agentic/collect-response! lp {:timeout-ms 5000})
    (is (= :tools (:phase blocked)) (pr-str blocked))
    (is (= ["bash"] (:tools blocked)))
    (is (= 1 (:turn blocked)))
    (is (re-find #"in tools \[bash\]" (str (:message blocked))))))

(deftest the-phase-reaches-the-sense-detail
  (let [shout {:agent-id "ling-ph" :event-type :blocked
               :message "bb-ling blocked"
               :data {:reason :no-progress :idle-ms 300000 :phase :tools
                      :tools ["bash" "read_file"]}}
        wire  (json/read-str (json/write-str shout) :key-fn keyword)
        heard (sense/perceive wire sense/open-receptor)]
    (is (= :sense/blocked (:sense/class heard)))
    (is (= :tools (get-in heard [:sense/detail :phase])))
    (is (= "bash,read_file" (get-in heard [:sense/detail :phase-tools])))
    (is (= "tools" (get-in (sense/sense->wire heard) ["detail" "phase"])))))
