(ns hive-agent.loop.bb-agentic-probe-test
  "The first :blocked shout of a run carries one probe of what the run is
   doing: the stacks of the run thread and of the threads doing its work
   (the LLM call worker, the tool batch workers), and for a :tools stall the
   tool's process tree with command lines and open fds read from /proc.
   One probe per run, whatever the number of :blocked shouts; a probe that
   fails costs the shout nothing.

   Collaborators are injected: a stub ILLMProvider behind
   bb-provider/provider->llm-fn, the real native bash through
   bridge/execute-tool-calls (gates passed by the ctx), the loop's :shout-fn
   and :stall-probe. Each test runs its own agent id; nothing is redefined."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.stall-probe :as stall-probe]
            [hive-agent.sixth-sense.core :as sense]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.shell-scope :as shell-scope]
            [hive-agent.test-support.wait :refer [await-shout]])
  (:import [java.io RandomAccessFile]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- start! [agent-id shouts llm-fn & {:as extra}]
  (doto (bba/make-bb-agentic-loop
         (merge {:agent-id agent-id :project-id "proj" :parent-id "coord-1"
                 :task "do the thing" :llm-fn llm-fn :chat-points? false
                 :max-turns 5 :stall-ms 100
                 :shout-fn (fn [a e d] (swap! shouts conj [a e d]) nil)}
                extra))
    (agentic/start! {})))

(defn- blocked [shouts]
  (vec (keep (fn [[_ e d]] (when (= :blocked e) d)) @shouts)))

(defn- await-blocked
  "The `n`th (1-based) :blocked shout's data, waiting up to 5 s; nil when none came."
  ([shouts] (await-blocked shouts 1))
  ([shouts n]
   (loop [i 0]
     (if-let [d (get (blocked shouts) (dec n))]
       d
       (when (< i 500) (Thread/sleep 10) (recur (inc i)))))))

(defn- scripted-provider
  "Answers each call with the next of `answers`: a response map, or a
   promise it waits on (up to 10 s) before answering `then`."
  [answers]
  (let [calls (atom -1)]
    (reify proto/ILLMProvider
      (chat-completion [_ _]
        (let [a (nth answers (min (swap! calls inc) (dec (count answers))))]
          (if (map? a)
            a
            (let [[gate then] a] (deref gate 10000 nil) then))))
      (chat-completion-stream [_ _] (throw (ex-info "no streaming" {}))))))

(def ^:private done {:role "assistant" :content "done" :finish_reason "stop"})

(defn- tool-call [id args]
  {:role "assistant"
   :tool_calls [{:id id :type "function"
                 :function {:name "bash" :arguments (json/write-str args)}}]})

;; =============================================================================
;; (a) a tool that hangs: the probe names its process
;; =============================================================================

(defn- tool-stall! [ready release command]
  (let [agent-id "ling-probe-tool"
        clock (atom 1000000)
        blocked (promise)
        registered (promise)
        register! stall-probe/register-process!
        shell-ports shell-scope/default-ports
        ctx (assoc bridge/empty-context
                   :agent-id agent-id :grant-refusal nil
                   :guard-decide (constantly {:verdict :allow}) :drain-fn (constantly nil))
        llm-fn (bb-provider/provider->llm-fn
                (scripted-provider [(tool-call "t-1" {:command command}) done])
                {:model "m" :provider :anthropic} #(bridge/execute-tool-calls ctx %)
                {:agent-id agent-id :llm-deadline-ms 0})]
    (with-redefs [shell-scope/default-ports #(assoc-in (shell-ports %) [:config :enabled?] false)
                  stall-probe/default-timeout-ms Long/MAX_VALUE
                  stall-probe/register-process!
                  (fn [id pid info]
                    (register! id pid info)
                    (when (= agent-id id) (deliver registered pid)))]
      (let [lp (start! agent-id (atom []) llm-fn
                       :clock #(deref clock)
                       :heavy-wait-fn (constantly nil) :wave-wait-fn (constantly nil)
                       :shout-fn (fn [_ event data]
                                   (when (= :blocked event) (deliver blocked data))))
            b (try
                @registered
                (is (= (int \R) (.read ^RandomAccessFile ready)) "the child is alive")
                (swap! clock + 100)
                @blocked
                (finally (.writeBytes ^RandomAccessFile release "go\n")))]
        (is (= :outcome/completed
               (:outcome-variant (agentic/collect-response! lp {:timeout-ms Long/MAX_VALUE}))))
        (is (nil? (stall-probe/registered agent-id)) "the finished tool is unregistered")
        b))))

(deftest a-hung-tool-is-named-by-its-process-in-the-probe
  (let [dir (Files/createTempDirectory "tool-stall-" (make-array FileAttribute 0))
        ready (.resolve dir "ready")
        release (.resolve dir "release")
        command (str "bash -c 'printf R > \"$1\"; read -r line < \"$2\"' probe-child "
                     ready " " release "; true")]
    (try
      (let [mkfifo (.start (ProcessBuilder. ["mkfifo" (str ready) (str release)]))]
        (when-not (zero? (.waitFor mkfifo))
          (throw (ex-info "mkfifo failed" {}))))
      (with-open [ready-in (RandomAccessFile. (.toFile ready) "rw")
                  release-out (RandomAccessFile. (.toFile release) "rw")]
        (let [b (tool-stall! ready-in release-out command)
              procs (get-in b [:probe :procs])
              tree (mapcat :tree procs)]
          (is (= :tools (:phase b)) (pr-str (dissoc b :probe)))
          (is (map? (:probe b)) (pr-str (:probe-error b)))
          (is (= ["bash"] (mapv :tool procs)) (pr-str procs))
          (is (= command (:command (first procs))))
          (is (some #(and (:parent %) (str/includes? (str (:cmdline %)) "probe-child")) tree)
              (pr-str tree))
          (is (every? #(vector? (:fds %)) tree))
          (is (some #(seq (:fds %)) tree) "open fds are listed")
          (is (re-find #"bash pid \d+" (str (:probe-summary b))))
          (is (some #(= :tool (:kind %)) (get-in b [:probe :stacks])))))
      (finally (doseq [p [ready release dir]] (Files/deleteIfExists p))))))

;; =============================================================================
;; (b) a hung LLM call: the stack shows the provider frame
;; =============================================================================

(defrecord HungProvider [gate]
  proto/ILLMProvider
  (chat-completion [_ _] (deref gate 10000 nil) done)
  (chat-completion-stream [_ _] (throw (ex-info "no streaming" {}))))

(deftest a-hung-llm-call-shows-the-provider-frame
  (let [agent-id "ling-probe-llm"
        shouts   (atom [])
        gate     (promise)
        llm-fn   (bb-provider/provider->llm-fn
                  (->HungProvider gate) {:model "m" :provider :anthropic} nil
                  {:agent-id agent-id :llm-deadline-ms 8000})
        lp       (start! agent-id shouts llm-fn)
        b        (await-blocked shouts)
        _        (deliver gate :go)
        result   (agentic/collect-response! lp {:timeout-ms 10000})
        stacks   (get-in b [:probe :stacks])
        frames   (fn [kind] (mapcat :frames (filter #(= kind (:kind %)) stacks)))]
    (is (= :llm (:phase b)) (pr-str (dissoc b :probe)))
    (testing "the LLM worker's stack holds the provider's chat-completion frame"
      (is (some #(re-find #"HungProvider\.chat_completion" %) (frames :llm))
          (pr-str stacks)))
    (testing "the run thread's stack is there, waiting on the call"
      (is (seq (frames :run)))
      (is (some #(str/includes? % "chat_with_retry") (frames :run)) (pr-str (frames :run))))
    (testing "frames are bounded"
      (is (every? #(<= (count (:frames %)) stall-probe/max-frames) stacks))
      (is (<= (count stacks) stall-probe/max-threads)))
    (is (= :outcome/completed (:outcome-variant result)))))

;; =============================================================================
;; (c) one probe per run; (d) a failing probe does not break the shout
;; =============================================================================

(defn- counting-probe [n]
  (reify stall-probe/IStallProbe
    (capture [_ req] (swap! n inc) {:stacks [{:thread "t" :kind :run :frames [(str (:agent-id req))]}]})))

(defn- answered-turn?
  "PRED: the progress shout of answered turn N (sent after its progress stamp)."
  [n]
  (fn [[_ e d]] (and (= :progress e) (= n (:turn d)))))

(deftest one-probe-per-run-across-several-blocked-shouts
  ;; Idle time is read on the run's clock port, so an episode is exactly a
  ;; held turn the test moves the clock past stall-ms: two held turns, two
  ;; episodes. The run's exit moves no clock and opens none.
  (let [agent-id "ling-probe-once"
        shouts   (atom [])
        n        (atom 0)
        now*     (atom 1000000)
        g1       (promise)
        g2       (promise)
        llm-fn   (bb-provider/provider->llm-fn
                  (scripted-provider [[g1 (tool-call "t-1" {:command "true"})] [g2 done]])
                  {:model "m" :provider :anthropic}
                  (fn [calls] (mapv (fn [c] {:role "tool" :tool_call_id (:id c) :content "ok"}) calls))
                  {:agent-id agent-id :llm-deadline-ms 0})
        lp       (start! agent-id shouts llm-fn :stall-probe (counting-probe n)
                         :clock #(deref now*))
        _        (swap! now* + 150)
        b1       (await-blocked shouts 1)
        _        (deliver g1 :go)
        _        (await-shout shouts (answered-turn? 1))
        _        (swap! now* + 150)
        b2       (await-blocked shouts 2)
        _        (deliver g2 :go)
        result   (agentic/collect-response! lp {:timeout-ms 10000})]
    (is (= :outcome/completed (:outcome-variant result)))
    (is (= 2 (count (blocked shouts))) "two stall episodes, two :blocked shouts")
    (is (= [150 150] (mapv :idle-ms (blocked shouts)))
        "each episode's idle time is the clock's advance")
    (is (= 1 @n) "the probe ran once")
    (is (= [agent-id] (get-in b1 [:probe :stacks 0 :frames])))
    (is (string? (:probe-summary b1)))
    (is (some? b2))
    (is (not (contains? b2 :probe)) (pr-str b2))
    (is (not (contains? b2 :probe-error)))))

(deftest a-failing-probe-does-not-break-the-shout
  (let [agent-id "ling-probe-fail"
        shouts   (atom [])
        gate     (promise)
        llm-fn   (bb-provider/provider->llm-fn
                  (->HungProvider gate) {:model "m" :provider :anthropic} nil
                  {:agent-id agent-id :llm-deadline-ms 0})
        lp       (start! agent-id shouts llm-fn
                         :stall-probe (reify stall-probe/IStallProbe
                                        (capture [_ _] (throw (ex-info "procfs gone" {})))))
        b        (await-blocked shouts)
        _        (deliver gate :go)
        result   (agentic/collect-response! lp {:timeout-ms 10000})]
    (is (some? b) "the :blocked shout still came")
    (is (= :llm (:phase b)))
    (is (= :no-progress (:reason b)))
    (is (re-find #"procfs gone" (str (:probe-error b))))
    (is (not (contains? b :probe)))
    (is (= :outcome/completed (:outcome-variant result)))))

(deftest a-slow-probe-is-cut-at-its-deadline
  (let [r (stall-probe/run-bounded!
           (reify stall-probe/IStallProbe (capture [_ _] (Thread/sleep 5000) {}))
           {} 50)]
    (is (re-find #"timed out after 50 ms" (:probe-error r)))))

(deftest the-probe-reaches-the-sense-detail
  (let [shout {:agent-id "ling-probe" :event-type :blocked
               :message "bb-ling blocked"
               :data {:reason :no-progress :phase :tools :tools ["bash"]
                      :probe-summary "tool pid 42: 42 `sleep 30` fds 3"}}
        wire  (json/read-str (json/write-str shout) :key-fn keyword)
        heard (sense/perceive wire sense/open-receptor)]
    (is (= "tool pid 42: 42 `sleep 30` fds 3" (get-in heard [:sense/detail :probe])))))
