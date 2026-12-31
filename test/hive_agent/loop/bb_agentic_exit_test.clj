(ns hive-agent.loop.bb-agentic-exit-test
  "A bb-ling run ends exactly once and says how: a limit is :truncated, a
   context overflow is :context-death with the error text, a kill is one
   :aborted shout delivered at once, a crash outside the kernel still
   delivers and shouts :error, and a run that stops making progress shouts
   :blocked, as does one stuck re-sending a call that keeps failing. Every
   shout carries the run's routing scope, task ids included."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.loop.repeat-break :as rb]
            [hive-agent.loop.events.bridge :as loop-events]
            [hive-agent.test-support.wait :refer [await-shout]]))

(def ^:private terminal? (comp xs/terminal-events second))

(defn- shout-port
  "A shout port that records every shout into the SHOUTS atom."
  [shouts]
  (fn [a e d] (swap! shouts conj [a e d]) nil))

(defn- run-loop!
  "Start a bb loop over LLM-FN with CFG, collecting every shout into SHOUTS
   through the loop's :shout-fn port. Returns the loop."
  [shouts llm-fn cfg]
  (let [loop (bba/make-bb-agentic-loop
              (merge {:agent-id    "ling-x"
                      :shout-fn    (shout-port shouts)
                      :project-id  "proj"
                      :parent-id   "coord-1"
                      :task        "do the thing"
                      :llm-fn      llm-fn
                      :chat-points? false
                      :stall-ms    0}
                     cfg))]
    (agentic/start! loop {})
    loop))

(defmacro ^:private with-shouts [[sym] & body]
  `(let [~sym (atom [])]
     ~@body))

(defn- terminal-shouts [shouts] (filterv terminal? @shouts))

(deftest a-normal-finish-shouts-completed-with-scope
  (with-shouts [shouts]
    (let [loop   (run-loop! shouts (fn [_ _] {:content "done"}) {})
          result (agentic/collect-response! loop {:timeout-ms 5000})
          [[_ ev data] :as ts] (terminal-shouts shouts)]
      (is (= 1 (count ts)))
      (is (= :completed ev))
      (is (= "coord-1" (:parent-id data)))
      (is (= "proj" (:project-id data)))
      (is (string? (:run-id data)))
      (is (= (:run-id data) (:ling-run-id result)) "the result names the same run")
      (testing "every shout of the run carries the routing scope"
        (is (every? (fn [[_ _ d]] (and (= "coord-1" (:parent-id d)) (= "proj" (:project-id d))))
                    @shouts))))))

(deftest terminal-exit-reaps-before-shout-even-on-abort
  (doseq [abort? [false true]]
    (let [order (atom [])
          loop (bba/make-bb-agentic-loop
                {:agent-id "reap-test" :task "test" :stall-ms 0
                 :chat-points? false
                 :llm-fn (if abort?
                           (fn [_ _] (Thread/sleep 5000) {:content "late"})
                           (fn [_ _] {:content "done"}))
                 :reap-fn (fn [run-id] (swap! order conj [:reap run-id]))
                 :shout-fn (fn [_ event _]
                             (when (xs/terminal-events event)
                               (swap! order conj [:terminal event])))})]
      (agentic/start! loop {})
      (when abort? (agentic/abort! loop))
      (agentic/collect-response! loop {:timeout-ms 5000})
      (is (= [:reap :terminal] (mapv first @order)))
      (is (string? (second (first @order)))))))

(deftest max-turns-is-truncated-not-completed
  (with-shouts [shouts]
    (let [loop (run-loop! shouts
                          (fn [_ _] {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]})
                          {:max-turns 2 :turn-budget {:initial 2 :hard-cap 2 :max-extensions 0
                                                      :wrap-up? false}})
          _    (agentic/collect-response! loop {:timeout-ms 5000})
          [[_ ev data] :as ts] (terminal-shouts shouts)]
      (is (= 1 (count ts)))
      (is (= :truncated ev))
      (is (= :max-turns (:termination data))))))

(deftest context-overflow-is-a-context-death-with-the-text
  (with-shouts [shouts]
    (let [loop   (run-loop! shouts
                            (fn [_ _] {:error {:error   :llm/call-failed
                                               :status  400
                                               :message "HTTP 400"
                                               :body    "prompt is too long: 250000 tokens > 200000 maximum"}})
                            {})
          result (agentic/collect-response! loop {:timeout-ms 5000})
          [[_ ev data] :as ts] (terminal-shouts shouts)]
      (is (= 1 (count ts)))
      (is (= :context-death ev))
      (is (= :context-overflow (:error/type data)))
      (is (re-find #"prompt is too long" (:error data)))
      (is (re-find #"prompt is too long" (:message data)) "the exit line says what it died of")
      (is (= :context-overflow (:error/type result))))))

(deftest a-kill-ends-at-once-with-one-aborted-shout
  (with-shouts [shouts]
    (let [gate   (promise)
          loop   (run-loop! shouts (fn [_ _] @gate {:content "late"}) {})
          _      (Thread/sleep 50)
          t0     (System/currentTimeMillis)
          answer (agentic/abort! loop)
          result (agentic/collect-response! loop {:timeout-ms 5000})
          took   (- (System/currentTimeMillis) t0)]
      (deliver gate :go)
      (Thread/sleep 100)
      (is (true? (:aborted? answer)))
      (is (< took 1000) "the collector returns at once, not after a timeout")
      (is (= :coordinator (:killed-by result)))
      (let [ts (terminal-shouts shouts)]
        (is (= 1 (count ts)) (pr-str ts))
        (is (= :aborted (second (first ts))))
        (is (= :coordinator (:killed-by (nth (first ts) 2)))))
      (testing "abort is idempotent"
        (agentic/abort! loop)
        (is (= 1 (count (terminal-shouts shouts))))))))

(deftest a-kill-delivers-an-aborted-outcome
  (with-shouts [shouts]
    (let [gate   (promise)
          loop   (run-loop! shouts (fn [_ _] @gate {:content "late"}) {})
          _      (Thread/sleep 50)
          answer (agentic/abort! loop)
          result (agentic/collect-response! loop {:timeout-ms 5000})]
      (deliver gate :go)
      (is (= :outcome/aborted (:outcome-variant (:result answer)))
          "abort! answers the result it ended the run with")
      (is (true? (:aborted? (:result answer))))
      (is (= :outcome/aborted (:outcome-variant result)) "the collector reads the same outcome")
      (is (= :session/aborted (:adt/variant (agentic/session-state loop)))))))

(deftest a-thrown-llm-step-is-shouted-and-kept-as-the-last-error
  (with-shouts [shouts]
    (let [loop     (run-loop! shouts (fn [_ _] (throw (ex-info "provider exploded" {}))) {})
          result   (agentic/collect-response! loop {:timeout-ms 5000})
          progress (filterv #(= :progress (second %)) @shouts)
          threw    (filterv #(re-find #"aborted/threw" (str (:message (nth % 2)))) progress)
          [[_ _ data]] threw]
      (is (= 1 (count threw)) (pr-str progress))
      (is (= "bb-ling turn 1 — aborted/threw: :loop/llm-threw" (:message data)))
      (is (= 1 (:turn data)) "the shout carries its turn as data")
      (is (= "do the thing" (:task data)))
      (is (= :outcome/error (:outcome-variant result)))
      (is (= :loop/llm-threw (:error (:error-cause result)))
          "the failed step is the run's :last-error, so it names the exit")
      (is (= "provider exploded" (:message (:error-cause result)))))))

(defn- deaf-call
  "An llm-fn that ignores interrupts (a provider blocked in socket IO) until
   GATE is delivered, then answers a tool call so the kernel asks again."
  [gate]
  (fn [_ _]
    (while (not (realized? gate))
      (try (Thread/sleep 10) (catch InterruptedException _)))
    (rb/with-tool-results
     {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]}
     [{:role "tool" :tool_call_id "t" :content "ok"}])))

(defn- await-thread-end!
  "Wait up to 3 s for the run thread of LP to return."
  [lp]
  (loop [n 0]
    (when (and (:thread-live? (agentic/cost lp)) (< n 300))
      (Thread/sleep 10)
      (recur (inc n)))))

(deftest a-killed-run-s-provider-thread-shouts-nothing-after-the-kill
  (with-shouts [shouts]
    (let [gate    (promise)
          lp      (run-loop! shouts (deaf-call gate) {:max-turns 5})
          _       (Thread/sleep 50)
          _       (agentic/abort! lp)
          _       (agentic/collect-response! lp {:timeout-ms 5000})
          at-kill (count @shouts)]
      (deliver gate :go)
      (await-thread-end! lp)
      (is (false? (:thread-live? (agentic/cost lp))) "the provider thread returned")
      (is (= :aborted (second (nth @shouts (dec at-kill)))) "the kill shouted :aborted last")
      (is (= [] (mapv (fn [[_ e d]] [e (:message d)]) (drop at-kill @shouts)))
          "the late reply and the next turn's abort send no shout"))))

(deftest a-crash-outside-the-kernel-still-delivers-and-shouts-error
  (with-shouts [shouts]
    (with-redefs [outcomes/outcome->result-map (fn [_] (throw (ex-info "projection exploded" {})))]
      (let [loop   (run-loop! shouts (fn [_ _] {:content "done"}) {})
            result (agentic/collect-response! loop {:timeout-ms 5000})
            [[_ ev data] :as ts] (terminal-shouts shouts)]
        (is (not (:timeout result)) "the result is delivered")
        (is (true? (:error result)))
        (is (= 1 (count ts)))
        (is (= :error ev))
        (is (re-find #"projection exploded" (:error data)))))))

(deftest a-thrown-llm-call-preserves-the-transcript-and-result
  (with-shouts [shouts]
    (let [entries (atom [])
          calls   (atom 0)]
      (with-redefs [loop-events/transcript-entry-recorded!
                    (fn [entry] (swap! entries conj entry))]
        (let [loop   (run-loop! shouts
                                (fn [_ _]
                                  (if (= 1 (swap! calls inc))
                                    (rb/with-tool-results
                                     {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]}
                                     [{:role "tool" :tool_call_id "t" :content "ok"}])
                                    (throw (ex-info "provider exploded" {}))))
                                {})
              result (agentic/collect-response! loop {:timeout-ms 5000})
              [[_ ev data] :as terminal] (terminal-shouts shouts)]
          (is (not (:timeout result)))
          (is (= :outcome/error (:outcome-variant result)))
          (is (some? (:result result)))
          (is (= 1 (count terminal)))
          (is (= :error ev))
          (is (not= :aborted ev))
          (is (= (:ling-run-id result) (:run-id data)))
          (is (some #(= :assistant (:role %)) @entries)
              "the prior exchange remains readable in the transcript after exit"))))))

(deftest a-run-with-no-progress-shouts-blocked-once
  ;; Idle time is read on the run's clock port: the turn is held, the clock
  ;; moves 150 ms, one episode. Nothing after the release moves it, so the
  ;; run's own exit, however long it takes, opens no second episode.
  (with-shouts [shouts]
    (let [now* (atom 1000000)
          gate (promise)
          loop (run-loop! shouts (fn [_ _] (deref gate 10000 nil) {:content "done"})
                          {:stall-ms 100 :clock #(deref now*)})
          _    (swap! now* + 150)
          b    (await-shout shouts #(= :blocked (second %)))]
      (deliver gate :go)
      (agentic/collect-response! loop {:timeout-ms 5000})
      (is (some? b) "the held turn shouted :blocked")
      (let [blocked (filter #(= :blocked (second %)) @shouts)]
        (is (= 1 (count blocked)))
        (is (= :no-progress (:reason (nth (first blocked) 2))))
        (is (= 150 (:idle-ms (nth (first blocked) 2)))
            "idle time is measured on the run's clock")))))

(defn- repeating-call
  "An llm-fn that sends the same bash call every turn, its result carrying
   `content` (what the tool bridge answered)."
  [content]
  (fn [_ _]
    (rb/with-tool-results
     {:tool_calls [{:id "t" :function {:name "bash" :arguments "{\"command\":\"ls\"}"}}]}
     [{:role "tool" :tool_call_id "t" :content content}])))

(def ^:private same-failure (repeating-call "Error: Timed out"))

(deftest a-repeating-failure-shouts-blocked-once-then-truncated
  (with-shouts [shouts]
    (let [loop   (run-loop! shouts same-failure {:max-turns 20 :repeat-break 3
                                                 :task-id "task-7" :kanban-task-id "kb-7"})
          result (agentic/collect-response! loop {:timeout-ms 5000})
          events (mapv second @shouts)
          blocked (filterv #(= :blocked (second %)) @shouts)
          [[_ ev data] :as ts] (terminal-shouts shouts)]
      (is (true? (:repeat-break? result)))
      (is (= 1 (count blocked)))
      (is (= {:reason :repeat-break :tool "bash" :count 3}
             (select-keys (nth (first blocked) 2) [:reason :tool :count])))
      (is (= {:parent-id "coord-1" :project-id "proj" :task-id "task-7" :kanban-task-id "kb-7"}
             (select-keys (nth (first blocked) 2) [:parent-id :project-id :task-id :kanban-task-id]))
          "the :blocked shout carries the routing scope")
      (is (= 1 (count ts)))
      (is (= :truncated ev))
      (is (= :repeat-break (:termination data)))
      (is (= 3 (:turns result)))
      (is (< (.indexOf events :blocked) (.indexOf events :truncated))
          "the :blocked shout precedes the terminal shout"))))

(deftest a-repeated-call-that-works-is-not-a-repeat-break
  (with-shouts [shouts]
    ;; Budget telemetry is outside this test's shout port. Do not let its
    ;; host event handler delay the kernel's max-turns exit past collection.
    (with-redefs [loop-events/budget-extension-decided! (fn [_] nil)]
      (let [loop (run-loop! shouts (repeating-call "file-a\nfile-b")
                            {:max-turns 5 :repeat-break 3
                             :turn-budget {:initial 5 :hard-cap 5 :max-extensions 0 :wrap-up? false}})
            result (agentic/collect-response! loop {:timeout-ms 5000})
            [[_ ev data]] (terminal-shouts shouts)]
        (is (not (:timeout result)) "the kernel exits before the collector deadline")
        (is (empty? (filter #(= :blocked (second %)) @shouts)))
        (is (= :truncated ev))
        (is (= :max-turns (:termination data)))))))

(deftest repeat-break-zero-disables-the-guard
  (with-shouts [shouts]
    (let [loop (run-loop! shouts same-failure
                          {:max-turns 5 :repeat-break 0
                           :turn-budget {:initial 5 :hard-cap 5 :max-extensions 0 :wrap-up? false}})
          _    (agentic/collect-response! loop {:timeout-ms 5000})
          [[_ ev data]] (terminal-shouts shouts)]
      (is (empty? (filter #(= :blocked (second %)) @shouts)))
      (is (= :truncated ev))
      (is (= :max-turns (:termination data))))))

(deftest every-shout-names-the-task-the-run-serves
  (with-shouts [shouts]
    (let [loop   (run-loop! shouts (fn [_ _] {:content "done"})
                            {:task-id "task-7" :kanban-task-id "kb-7"})
          result (agentic/collect-response! loop {:timeout-ms 5000})
          [[_ ev data]] (terminal-shouts shouts)]
      (is (= :completed ev))
      (is (= {:task-id "task-7" :kanban-task-id "kb-7" :run-id (:ling-run-id result)}
             (select-keys data [:task-id :kanban-task-id :run-id]))
          "the terminal shout carries the ids the adapter's own exit shout carries")
      (is (every? (fn [[_ _ d]] (and (= "task-7" (:task-id d)) (= "kb-7" (:kanban-task-id d))))
                  @shouts)
          "so does every other shout of the run"))))

(deftest a-run-with-no-task-ids-shouts-none
  (with-shouts [shouts]
    (let [loop (run-loop! shouts (fn [_ _] {:content "done"}) {})
          _    (agentic/collect-response! loop {:timeout-ms 5000})]
      (is (not-any? (fn [[_ _ d]] (or (contains? d :task-id) (contains? d :kanban-task-id)))
                    @shouts)))))

(defn- scripted
  "An llm-fn answering with `responses` in order; the last one repeats."
  [responses]
  (let [left (atom responses)]
    (fn [_ _]
      (let [[r & more] @left]
        (when more (reset! left more))
        r))))

(def ^:private listing
  (rb/with-tool-results
   {:tool_calls [{:id "t" :function {:name "bash" :arguments "{\"command\":\"ls\"}"}}]}
   [{:role "tool" :tool_call_id "t" :content "file-a\nfile-b"}]))

(deftest an-empty-reply-that-recovers-completes
  (with-shouts [shouts]
    (let [loop   (run-loop! shouts (scripted [listing {:content ""} {:content "done"}]) {})
          result (agentic/collect-response! loop {:timeout-ms 5000})
          [[_ ev] :as ts] (terminal-shouts shouts)]
      (is (= :outcome/completed (:outcome-variant result)))
      (is (= "done" (:result result)))
      (is (= 1 (count ts)))
      (is (= :completed ev)))))

(deftest always-empty-ends-as-an-error-never-completed
  (with-shouts [shouts]
    (let [loop   (run-loop! shouts (scripted [listing {:content " "}])
                            {:max-turns 50 :empty-reply-retries 2 :task-id "task-9"})
          result (agentic/collect-response! loop {:timeout-ms 5000})
          [[_ ev data] :as ts] (terminal-shouts shouts)]
      (is (= :outcome/empty-reply (:outcome-variant result)))
      (is (true? (:empty-reply? result)))
      (is (= 4 (:turns result)) "a tool turn, then an empty reply and two nudged retries")
      (is (= :empty-reply (:error/type result)))
      (is (= :session/errored (:adt/variant (agentic/session-state loop))))
      (is (= 1 (count ts)))
      (is (= :error ev) "an empty run is announced as a failure")
      (is (not-any? #(= :completed (second %)) @shouts))
      (is (= :empty-reply (:termination data)))
      (is (= :empty-reply (:error/type data)))
      (is (re-find #"last tool result: file-a" (:error data))
          "the exit names the last tool result the model was answering")
      (is (= "task-9" (:task-id data))))))

(deftest every-loop-outcome-has-its-terminal-shout
  (testing "each LoopOutcome, as the loop delivers it, maps to one terminal event"
    (doseq [[variant fields] {:outcome/completed      {:result "ok" :turns 1 :tool-calls-made 0 :kg-path ""}
                              :outcome/aborted        {:turns 1 :tool-calls-made 0 :kg-path ""}
                              :outcome/error          {:result "x" :turns 1 :tool-calls-made 0 :kg-path ""}
                              :outcome/max-turns      {:result "x" :turns 1 :tool-calls-made 0 :kg-path ""}
                              :outcome/constraint-hit {:constraint :c :turns 1 :tool-calls-made 0
                                                       :kg-path "" :detail {}}
                              :outcome/repeat-break   {:result "x" :turns 1 :tool-calls-made 0 :kg-path ""}
                              :outcome/empty-reply    {:result "x" :turns 1 :tool-calls-made 0 :kg-path ""}}]
      (let [o        (outcomes/loop-outcome variant fields)
            enriched (bba/enrich-result o (outcomes/outcome->result-map o))
            {:keys [event-type]} (xs/exit-signal (bba/run-exit enriched {}))]
        (is (contains? xs/terminal-events event-type) (str variant))
        (is (= (= :outcome/completed variant) (= :completed event-type))
            (str variant " is announced :completed only when it completed"))))))
