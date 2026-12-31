(ns hive-agent.loop.exit-signal-test
  "The ling exit contract: every way a run can end maps to exactly one
   terminal shout, a limit is never announced as a completion, a context
   overflow is named, and the routing keys ride on the data."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-dsl.adt :as adt]))

(def ^:private sample-outcome
  "One value per LoopOutcome variant, with the fields its schema needs."
  {:outcome/completed      {:result "ok" :turns 1 :tool-calls-made 0 :kg-path ""}
   :outcome/aborted        {:turns 1 :tool-calls-made 0 :kg-path ""}
   :outcome/error          {:result "boom" :turns 1 :tool-calls-made 0 :kg-path ""}
   :outcome/max-turns      {:result "[MAX_TURNS]" :turns 5 :tool-calls-made 0 :kg-path ""}
   :outcome/constraint-hit {:constraint :budget-exceeded :turns 2 :tool-calls-made 0
                            :kg-path "" :detail {}}
   :outcome/repeat-break   {:result "loop" :turns 3 :tool-calls-made 3 :kg-path ""}
   :outcome/empty-reply    {:result "[EMPTY_REPLY]" :turns 7 :tool-calls-made 2 :kg-path ""}
   :outcome/time-budget    {:result "[TIME_BUDGET]" :turns 4 :tool-calls-made 1 :kg-path ""}
   :outcome/context-budget {:result "[CONTEXT_BUDGET]" :turns 4 :tool-calls-made 1 :kg-path ""}
   :outcome/truncated      {:result "[TRUNCATED]" :turns 6 :tool-calls-made 2 :kg-path ""}
   :outcome/parked         {:result "[PARKED] awaiting a-1" :turns 2 :tool-calls-made 1 :kg-path ""
                            :awaiter-id "a-1"}})

(def ^:private expected-event
  {:outcome/completed      :completed
   :outcome/aborted        :aborted
   :outcome/error          :error
   :outcome/max-turns      :truncated
   :outcome/constraint-hit :truncated
   :outcome/repeat-break   :truncated
   :outcome/empty-reply    :error
   :outcome/time-budget    :truncated
   :outcome/context-budget :truncated
   :outcome/truncated      :truncated
   :outcome/parked         :parked})

(deftest every-loop-outcome-has-its-terminal-event
  (testing "the tripwire: a new LoopOutcome variant fails here until it is given an event"
    (is (= (adt/type-variants :LoopOutcome) (set (keys expected-event))))
    (is (= (adt/type-variants :LoopOutcome) (set (keys sample-outcome)))))
  (doseq [[variant fields] sample-outcome]
    (let [result (outcomes/outcome->result-map (outcomes/loop-outcome variant fields))
          exit   {:termination (xs/result->termination result)}]
      (is (= (expected-event variant) (xs/exit-event exit)) (str variant)))))

(deftest every-termination-is-registered
  (testing "each discriminator's termination has an event; every event is terminal"
    (doseq [[_ t] xs/result-discriminators]
      (is (contains? xs/termination->event t) (str t)))
    (is (every? xs/terminal-events (vals xs/termination->event)))
    (is (every? xs/terminal-events (vals xs/error-type->event)))))

(deftest a-limit-is-truncated-with-its-termination
  (doseq [t [:max-turns :constraint-hit :budget :repeat-break :time-budget]]
    (let [{:keys [event-type data]} (xs/exit-signal {:termination t :run-id "r1"})]
      (is (= :truncated event-type))
      (is (= t (:termination data)))
      (is (= "r1" (:run-id data))))))

(deftest a-parked-run-is-neither-a-failure-nor-a-completion
  (let [result (outcomes/outcome->result-map
                (outcomes/loop-outcome :outcome/parked (:outcome/parked sample-outcome)))
        exit   {:termination (xs/result->termination result)
                :awaiter-id  (:awaiter-id result)
                :run-id      "r1"}
        {:keys [event-type data]} (xs/exit-signal exit)]
    (is (true? (:parked? result)))
    (is (= :parked (xs/result->termination result)))
    (is (= :parked event-type))
    (is (contains? xs/terminal-events :parked))
    (is (not (xs/failure? exit)))
    (is (not (contains? xs/failure-events :parked)))
    (is (= {:termination :parked :run-id "r1" :awaiter-id "a-1"} data))
    (is (not (contains? data :error)))
    (is (not (contains? data :error/type)))
    (testing "the awaiter id survives an event builder that keeps exit-keys"
      (is (= "a-1" (:awaiter-id (xs/exit-scope {:awaiter-id "a-1" :junk 1})))))
    (testing "an error outranks a park; a park outranks a limit"
      (is (= :error (xs/result->termination {:error true :parked? true})))
      (is (= :parked (xs/result->termination {:parked? true :max-turns? true}))))))

(deftest an-empty-reply-exit-is-an-error-never-completed
  (let [{:keys [event-type data]} (xs/exit-signal {:termination :empty-reply
                                                   :error/type  :empty-reply
                                                   :error       "[EMPTY_REPLY] x"
                                                   :run-id      "r1"})]
    (is (= :error event-type))
    (is (xs/failure? {:termination :empty-reply}))
    (is (= :empty-reply (:termination data)))
    (is (= :empty-reply (:error/type data)))
    (is (= "[EMPTY_REPLY] x" (:error data)))
    (is (= "r1" (:run-id data)))))

(deftest a-normal-finish-is-completed
  (is (= {:event-type :completed :data {:termination :completed}}
         (xs/exit-signal {:termination :completed}))))

(deftest context-overflow-is-a-context-death
  (let [{:keys [event-type data]} (xs/exit-signal {:termination :error
                                                   :error/type  :context-overflow
                                                   :error       "prompt is too long"})]
    (is (= :context-death event-type))
    (is (= :context-overflow (:error/type data)))
    (is (= "prompt is too long" (:error data))))
  (testing "JSON spellings are accepted"
    (is (= :context-death (xs/exit-event {:termination "error" :error/type "context-overflow"})))
    (is (= :truncated (xs/exit-event {:termination "max-turns"})))))

(deftest an-error-carries-type-and-short-text
  (let [long-text (apply str (repeat 2000 "x"))
        {:keys [event-type data]} (xs/exit-signal {:termination :error
                                                   :error/type  :rate-limited
                                                   :error       long-text})]
    (is (= :error event-type))
    (is (= :rate-limited (:error/type data)))
    (is (<= (count (:error data)) xs/error-text-max)))
  (testing ":unknown is not a type worth announcing"
    (is (not (contains? (:data (xs/exit-signal {:termination :error :error/type :unknown}))
                        :error/type))))
  (testing "a timeout is an error"
    (is (= :error (xs/exit-event {:termination :timeout})))))

(deftest the-error-type-survives-a-json-hop
  (testing "clojure.data.json writes :error/type as \"type\"; the plain :error-type keeps its name"
    (let [data (:data (xs/exit-signal {:termination :error :error/type :rate-limited :error "429"}))
          wire (json/read-str (json/write-str data))]
      (is (= :rate-limited (:error-type data)))
      (is (= "rate-limited" (get wire "error-type")))
      (is (not (contains? wire "error/type")))))
  (testing "a successful exit carries no error type"
    (is (not (contains? (:data (xs/exit-signal {:termination :completed})) :error-type)))))

(deftest routing-keys-ride-on-the-data
  (let [data (:data (xs/exit-signal {:termination :completed :run-id "r" :parent-id "c"
                                     :project-id "p" :task-id "t1" :kanban-task-id "k/1"}))]
    (is (= {:termination :completed :run-id "r" :parent-id "c" :project-id "p"
            :task-id "t1" :kanban-task-id "k/1"}
           data)))
  (is (= {:termination :completed} (:data (xs/exit-signal {:termination :completed :task-id nil})))
      "absent keys stay absent"))

(deftest a-kill-is-aborted-and-names-the-killer
  (is (= {:event-type :aborted
          :data       {:termination :aborted :killed-by :coordinator
                       :parent-id "coord" :project-id "p"}}
         (xs/exit-signal {:termination :aborted :parent-id "coord" :project-id "p"})))
  (is (= :aborted (xs/exit-event {:termination :aborted :killed-by :coordinator})))
  (is (= :aborted (xs/exit-event {:termination "aborted" :killed-by "coordinator"})) "JSON spelling"))

(deftest only-a-deliberate-kill-is-aborted
  (testing "the deliberate killers are data, and every one of them aborts"
    (is (contains? xs/deliberate-killers :coordinator))
    (doseq [k xs/deliberate-killers]
      (is (xs/deliberate-kill? {:termination :aborted :killed-by k}) (str k))
      (is (= :aborted (xs/exit-event {:termination :aborted :killed-by k})))))
  (testing "a session-registry eviction ended a live ling: an :error the coordinator hears"
    (let [{:keys [event-type data]} (xs/exit-signal {:termination :aborted
                                                     :killed-by   :session-registry
                                                     :run-id      "r1"
                                                     :parent-id   "coordinator:s1"})]
      (is (= :error event-type))
      (is (xs/undeliberate-kill? {:termination :aborted :killed-by :session-registry}))
      (is (= {:termination :aborted :killed-by :session-registry
              :error/type :evicted :error-type :evicted
              :error "Killed by session-registry"
              :run-id "r1" :parent-id "coordinator:s1"}
             data))))
  (testing "an unregistered killer names itself as the error type"
    (let [{:keys [event-type data]} (xs/exit-signal {:termination :aborted :killed-by :reaper
                                                     :error "reaped"})]
      (is (= :error event-type))
      (is (= :reaper (:error/type data)))
      (is (= "reaped" (:error data)))))
  (testing "a kill that is not an abort is not reclassified"
    (is (= :completed (xs/exit-event {:termination :completed :killed-by :session-registry})))))

(deftest failures-are-never-deliberate-aborts
  (doseq [[label exit] [[:loop-exception {:termination :error :error "kernel exploded"}]
                        [:provider-failure {:termination :error :error/type :rate-limited
                                            :error "provider failed"}]
                        [:tool-crash {:termination :error :error "tool crashed"}]
                        [:undeliberate-kill {:termination :aborted :killed-by :reaper}]]]
    (testing (name label)
      (let [{:keys [event-type data]} (xs/exit-signal (assoc exit :run-id "ling-run"))]
        (is (= :error event-type))
        (is (not (xs/deliberate-kill? exit)))
        (is (= "ling-run" (:run-id data)))
        (is (xs/failure? exit)))))
  (testing "only configured killers can deliberately abort"
    (doseq [killer xs/deliberate-killers]
      (is (= :aborted (xs/exit-event {:termination :aborted :killed-by killer}))))))

(deftest an-unnamed-ending-is-never-a-success
  (is (= :error (xs/exit-event {:termination :invented-tomorrow})))
  (is (= :error (xs/exit-event {}))))

(defspec exit-signal-is-total 300
  (prop/for-all [termination (gen/one-of [(gen/elements (vec (keys xs/termination->event)))
                                          gen/keyword
                                          (gen/return nil)])
                 etype       (gen/one-of [(gen/elements [:context-overflow :rate-limited :unknown])
                                          (gen/return nil)])
                 text        (gen/one-of [gen/string-ascii (gen/return nil)])]
    (let [{:keys [event-type data]} (xs/exit-signal {:termination termination
                                                     :error/type  etype
                                                     :error       text})]
      (and (contains? xs/terminal-events event-type)
           (keyword? (:termination data))
           (or (nil? (:error data)) (<= (count (:error data)) xs/error-text-max))
           (= (= :context-overflow etype) (= :context-death event-type))))))

(deftest short-error-bounds
  (is (nil? (xs/short-error nil)))
  (is (= "abc" (xs/short-error "abc")))
  (is (= xs/error-text-max (count (xs/short-error (apply str (repeat 900 "y")))))))

(deftest routing-scope-keeps-the-routing-keys-that-carry-a-value
  (is (= {:run-id "r" :parent-id "p" :task-id "t" :kanban-task-id "k"}
         (xs/routing-scope {:run-id "r" :parent-id "p" :project-id nil
                            :task-id "t" :kanban-task-id "k" :task "the brief"})))
  (is (= {} (xs/routing-scope nil))))
