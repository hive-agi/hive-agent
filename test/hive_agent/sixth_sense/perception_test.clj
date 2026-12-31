(ns hive-agent.sixth-sense.perception-test
  "What a ling's shout is perceived as under the shared event contract:
   event-type aliases, the :sense/truncated class, a \"FAILED:\" progress
   shout, the whitelisted :sense/detail, parent/project read from :data, and
   collapsing one run's duplicate terminal shouts."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest testing is]]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.detail :as detail]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.schema :as schema]
            [hive-agent.sixth-sense.state :as state]))

(defn- shout [et & {:as kv}]
  (merge {:agent-id "ling-1" :event-type et :message "hello" :timestamp 1000} kv))

(defn- cls [s] (:sense/class (core/perceive (classes/registry) {} s)))

(deftest aliases-canonicalise-before-classification
  (doseq [[et want] [["done" :sense/completed] [:finished :sense/completed]
                     ["complete" :sense/completed] ["SUCCESS" :sense/completed]
                     ["failed" :sense/error] [:failure :sense/error] ["fail" :sense/error]
                     ["warn" :sense/error] ["exception" :sense/error]
                     ["question" :sense/blocked] [:need-input :sense/blocked]
                     ["needs-input" :sense/blocked] ["help" :sense/blocked]
                     ["stuck" :sense/blocked] ["waiting" :sense/blocked]
                     ["prompt-stall" :sense/blocked] ["prompt_stall" :sense/blocked]
                     ["context-overflow" :sense/context-death]]]
    (testing (pr-str et)
      (is (= want (cls (shout et)))))))

(deftest a-429-backoff-line-is-a-rate-limited-sense
  ;; an earlier bug report: a throttled LLM call read as a silent hang
  (is (= :sense/rate-limited
         (cls (shout :progress :message "LLM rate-limited (HTTP 429): retry 1/5 in 1000 ms"
                     :data {:reason :llm/backoff :status 429 :wait-ms 1000 :attempt 0}))))
  (is (= :sense/rate-limited
         (cls (shout "progress" :data {:reason "llm/backoff" :status "429"})))
      "the JSON spellings")
  (is (nil? (cls (shout :progress :data {:reason :llm/backoff :status 529 :wait-ms 6000})))
      "an overload backoff stays telemetry")
  (is (nil? (cls (shout :progress :data {:status 429})))
      "a 429 without the backoff reason is not this line"))

(deftest event-type-reads-every-shape
  (is (= :completed (classes/event-type {:event_type "done"})))
  (is (= :done (classes/raw-event-type {:event_type "done"})))
  (is (= :ask (classes/event-type {:type :ask})))
  (is (= :done (classes/event-type {} {:event-type :done})) "an explicit empty table aliases nothing"))

(deftest a-new-alias-is-one-registration
  (try
    (is (= :wrapped (classes/register-alias! :wrapped :completed)))
    (is (= :sense/completed (cls (shout "wrapped"))))
    (classes/unregister-alias! :wrapped)
    (is (nil? (cls (shout "wrapped"))))
    (is (thrown? clojure.lang.ExceptionInfo (classes/with-alias {} "x" :completed)))
    (finally (classes/reset-aliases!))))

(deftest truncated-is-its-own-sense
  (is (= :sense/truncated (cls (shout :truncated :data {:termination :max-turns}))))
  (is (= :sense/truncated (cls (shout :completed :data {:termination :budget}))))
  (is (= :sense/truncated (cls (shout "completed" :data {:termination "constraint-hit"})))
      "over JSON")
  (is (= :sense/truncated (cls (shout "done" :data {:termination "max-turns"}))) "through an alias")
  (doseq [t [nil :completed "done"]]
    (is (= :sense/completed (cls (shout :completed :data {:termination t}))) (pr-str t)))
  (is (contains? (classes/class-set (classes/registry)) :sense/truncated)))

(deftest a-failed-progress-step-is-an-error-by-registration
  (is (= :sense/error (cls (shout :progress :message "FAILED: step 3 lint"))))
  (is (nil? (cls (shout :progress :message "step 3 FAILED: later"))) "only a leading FAILED:")
  (is (nil? (cls (shout :progress :message "turn 4"))))
  (testing "registered as a further perceiver of :sense/error, not a special case"
    (is (= :sense/error (:sense/class (get classes/default-registry :sense.error/progress-failed))))
    (is (nil? (core/perceive (classes/without-class classes/default-registry :sense.error/progress-failed)
                             {} (shout :progress :message "FAILED: x")))
        "removing that one registration removes only it")
    (is (= :sense/error (cls (shout :error))) "the plain :sense/error registration is untouched")))

(deftest context-overflow-error-type-over-json
  (is (= :sense/context-death (cls (shout :error :data {:error/type "context-overflow"}))))
  (is (= :sense/context-death (cls (shout "failed" :data {:error-type "context-overflow"})))))

(deftest an-exit-shout-keeps-its-error-type-and-task-across-a-json-hop
  (testing "the exit contract's plain :error-type and task ids survive the node hop"
    (let [{:keys [event-type data]} (xs/exit-signal {:termination :aborted :killed-by :session-registry
                                                     :run-id "r-2" :task-id "t-2" :kanban-task-id "k/2"})
          hopped (json/read-str (json/write-str {:agent-id "ling-1" :event-type event-type :data data})
                                :key-fn keyword)
          s      (core/perceive (classes/registry) {} hopped)]
      (is (= :sense/error (:sense/class s)))
      (is (= {:termination :aborted :error/type :evicted :run-id "r-2"
              :task-id "t-2" :kanban-task-id "k/2"}
             (:sense/detail s)))))
  (testing "a context overflow stays a context death after the hop"
    (let [{:keys [event-type data]} (xs/exit-signal {:termination :error :error/type :context-overflow
                                                     :error "prompt is too long"})
          hopped (json/read-str (json/write-str {:agent-id "ling-1" :event-type event-type :data data})
                                :key-fn keyword)]
      (is (nil? (get-in hopped [:data :error/type])) "the namespaced key is lost on the wire")
      (is (classes/context-death? (assoc hopped :event-type "error")))
      (is (= :sense/context-death (cls hopped))))))

(deftest detail-is-a-whitelisted-projection-of-data
  (let [s (core/perceive (classes/registry) {}
                         (shout :truncated
                                :task (apply str (repeat 300 "t"))
                                :data {:termination :max-turns :run-id "r-1" :task_id "T9"
                                       :idle-ms 1500.0 :secret "no" :error/type :budget
                                       :reason "no-progress" :kanban-task-id :k/k1
                                       :nested {:x 1}}))]
    (is (schema/valid-sense? s))
    (is (= {:termination :max-turns :run-id "r-1" :task-id "T9" :idle-ms 1500
            :error/type :budget :reason :no-progress :kanban-task-id "k/k1"
            :task (apply str (repeat 200 "t"))}
           (:sense/detail s)))
    (testing "wire names, keyword values as names, JSON-safe"
      (is (= {"termination" "max-turns" "run-id" "r-1" "task-id" "T9" "idle-ms" 1500
              "error-type" "budget" "reason" "no-progress" "kanban-task-id" "k/k1"
              "task" (apply str (repeat 200 "t"))}
             (get (json/read-str (json/write-str (core/sense->wire s))) "detail")))))
  (testing "omitted when nothing is whitelisted"
    (let [s (core/perceive (classes/registry) {} (shout :blocked :data {:secret 1}))]
      (is (not (contains? s :sense/detail)))
      (is (not (contains? (core/sense->wire s) "detail")))))
  (testing "an ask's id reaches the detail"
    (is (= "a-1" (get-in (core/perceive (classes/registry) {} (shout :ask :ask-id "a-1")) [:sense/detail :ask-id])))))

(deftest a-new-detail-field-is-one-registration
  (try
    (detail/register-field! {:detail/key :wave :wire "wave" :read (detail/data-at :wave)})
    (is (= {:wave 3} (:sense/detail (core/perceive (classes/registry) {} (shout :blocked :data {:wave 3})))))
    (detail/unregister-field! :wave)
    (is (nil? (:sense/detail (core/perceive (classes/registry) {} (shout :blocked :data {:wave 3})))))
    (is (thrown? clojure.lang.ExceptionInfo (detail/with-field [] {:detail/key :x})))
    (finally (detail/reset-fields!))))

(deftest parent-and-project-fall-back-to-data
  (let [s (core/perceive (classes/registry) {} (shout :completed :data {:parent-id "coord" :project-id "hive"}))]
    (is (= ["coord" "hive"] [(:sense/parent s) (:sense/project s)])))
  (let [s (core/perceive (classes/registry) {} (shout :completed :data {:parent_id "coord" :project_id "hive"}))]
    (is (= ["coord" "hive"] [(:sense/parent s) (:sense/project s)])))
  (is (= "top" (:sense/parent (core/perceive (classes/registry) {} (shout :completed :parent-id "top" :data {:parent-id "d"}))))
      "the shout's own key wins"))

(deftest terminality-is-registration-data
  (testing "completed/truncated/error/context-death/parked end a run; ask/blocked and a FAILED: step do not"
    (is (= #{:sense/completed :sense/truncated :sense/error :sense/context-death :sense/parked}
           (into #{} (comp (filter :terminal?) (map :sense/class)) classes/builtin-specs)))
    (is (nil? (:terminal? (get classes/default-registry :sense.error/progress-failed)))))
  (testing "perceive records it on the sense"
    (is (true? (:sense/terminal? (core/perceive (classes/registry) {} (shout :completed)))))
    (is (true? (:sense/terminal? (core/perceive (classes/registry) {} (shout :error :data {:error/type "context-overflow"})))))
    (is (not (contains? (core/perceive (classes/registry) {} (shout :blocked)) :sense/terminal?)))
    (is (not (contains? (core/perceive (classes/registry) {} (shout :progress :message "FAILED: x")) :sense/terminal?)))
    (is (schema/valid-sense? (core/perceive (classes/registry) {} (shout :completed))))
    (is (not (contains? (core/sense->wire (core/perceive (classes/registry) {} (shout :completed))) "terminal?"))
        "not part of the wire contract")))

(deftest one-runs-terminal-senses-are-logged-once
  (let [s (state/->sensorium {:clock (constantly 0) :epoch "e"})]
    (state/sense! s (shout :completed :shout-id "via-loop" :data {:run-id "R1"}))
    (state/sense! s (shout "done" :shout-id "via-mcp" :data {:run-id "R1"}))
    (state/sense! s (shout :completed :shout-id "other-run" :data {:run-id "R2"}))
    (state/sense! s (shout :error :shout-id "err-same-run" :data {:run-id "R1"}))
    (state/sense! s (shout :completed :agent-id "ling-2" :shout-id "other-agent" :data {:run-id "R1"}))
    (state/sense! s (shout :completed :shout-id "no-run-1"))
    (state/sense! s (shout :completed :shout-id "no-run-2"))
    (is (= ["via-loop" "other-run" "err-same-run" "other-agent" "no-run-1" "no-run-2"]
           (mapv :sense/id (:senses (state/drain s nil))))))
  (testing "a run's non-terminal senses are all kept"
    (let [s (state/->sensorium {:clock (constantly 0) :epoch "e"})]
      (state/sense! s (shout :blocked :shout-id "b1" :data {:run-id "R1" :reason :no-progress}))
      (state/sense! s (shout :blocked :shout-id "b2" :data {:run-id "R1" :reason :prompt-stall}))
      (state/sense! s (shout :completed :shout-id "c1" :data {:run-id "R1"}))
      (state/sense! s (shout :completed :shout-id "c2" :data {:run-id "R1"}))
      (is (= ["b1" "b2" "c1"] (mapv :sense/id (:senses (state/drain s nil)))))))
  (testing "pure: duplicate? by id, or by run for a terminal sense only"
    (let [a {:sense/id "a" :sense/agent "l" :sense/class :sense/completed
             :sense/terminal? true :sense/detail {:run-id "R"}}
          l (slog/append (slog/empty-log "e") a)]
      (is (slog/duplicate? l (assoc a :sense/id "b")))
      (is (slog/duplicate? l (assoc a :sense/detail {})))
      (is (not (slog/duplicate? l (assoc a :sense/id "b" :sense/detail {:run-id "S"}))))
      (let [blk (assoc a :sense/class :sense/blocked :sense/terminal? nil)
            l2  (slog/append (slog/empty-log "e") blk)]
        (is (nil? (slog/run-key blk)))
        (is (not (slog/duplicate? l2 (assoc blk :sense/id "b"))))))))
