(ns hive-agent.sixth-sense.exit-fold-test
  "Lifecycle exits against STUB ports: a stub delivery registry fans shouts
   into a real sensorium, a stub project resolver stands in for the host
   swarm registry, and a RECORDING listener counts what was stored."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.schema :as schema]
            [hive-agent.sixth-sense.state :as state]))

(defprotocol StubDeliveryChannel
  (channel-id [this])
  (available? [this])
  (deliver! [this event]))

(defn- rig
  "A sensorium fed by a stub fanout. `projects` is the stub registry
   {agent project}; every resolver call is recorded."
  ([] (rig {}))
  ([projects]
   (let [channels (atom {})
         port     {:protocol    StubDeliveryChannel
                   :register!   (fn [ch] (swap! channels assoc (channel-id ch) ch))
                   :unregister! (fn [id] (swap! channels dissoc id))}
         lookups  (atom [])
         stored   (atom [])
         lkey     (keyword "exit-fold-test" (str (random-uuid)))
         s        (state/->sensorium {:clock      (constantly 777)
                                      :project-fn (fn [a] (swap! lookups conj a) (get projects a))})
         src      (collect/delivery-channel-source (constantly port))]
     (collect/attach! src (partial state/sense! s))
     (state/listen! lkey (fn [sense] (swap! stored conj (:sense/id sense))))
     {:s s :lookups lookups :stored stored
      :fanout! (fn [event] (doseq [ch (vals @channels)] (deliver! ch event)))
      :stop!   (fn [] (state/unlisten! lkey) (collect/detach! src))})))

(defn- senses [s] (:senses (state/drain s nil)))

(defn- own-completion [agent]
  {:agent-id agent :event-type :completed :project-id "hive-agent" :parent-id "coord"
   :shout-id (str agent "-done") :message "PR: https://gitea.example/pulls/7"})

(defn- loop-exit
  ([agent] (loop-exit agent "completed" nil))
  ([agent variant run]
   {:agent-id agent :event-type (if (= "completed" variant) :completed :error)
    :project-id "global"
    :message (str "bb-ling exit — variant=" variant " turns=32 tool-calls=31"
                  (when run (str " run=" run)))}))

(defn- spawn-completed [agent]
  {:agent-id agent :event-type :completed :project-id "global"
   :message "Completed turns=32 tool-calls=31" :data {:turns 32 :tool-calls 31}})

(deftest one-completion-one-sense
  (let [{:keys [s stored fanout! stop!]} (rig)]
    (fanout! (own-completion "l1"))
    (fanout! (loop-exit "l1"))
    (fanout! (spawn-completed "l1"))
    (let [[sense :as all] (senses s)]
      (is (= 1 (count all)) "both lifecycle lines fold into the ling's own shout")
      (is (= "PR: https://gitea.example/pulls/7" (:sense/text sense)))
      (is (= "hive-agent" (:sense/project sense)))
      (is (= {:termination :completed :turns 32 :tool-calls 31
              :exits #{:loop-exit :spawn-completed}}
             (:sense/detail sense)))
      (is (schema/valid-sense? sense))
      (is (= {"termination" "completed" "turns" 32 "tool-calls" 31
              "exits" ["loop-exit" "spawn-completed"]}
             (get (core/sense->wire sense) "detail"))))
    (is (= ["l1-done"] @stored) "listeners hear one sense, not three")
    (stop!)))

(deftest exit-without-a-completion-shout-is-still-one-sense
  (testing "the ling exited without reporting: exactly one sense, real project"
    (let [{:keys [s lookups fanout! stop!]} (rig {"l2" "hive-mcp"})]
      (fanout! (loop-exit "l2"))
      (fanout! (spawn-completed "l2"))
      (let [[sense :as all] (senses s)]
        (is (= 1 (count all)))
        (is (= :sense/completed (:sense/class sense)))
        (is (= "hive-mcp" (:sense/project sense)) "the registry names the project, not \"global\"")
        (is (= #{:loop-exit :spawn-completed} (get-in sense [:sense/detail :exits]))))
      (is (= ["l2"] @lookups) "the second line reuses the first sense's project")
      (stop!)))
  (testing "an agent the registry does not know keeps the shout's project"
    (let [{:keys [s fanout! stop!]} (rig)]
      (fanout! (loop-exit "l3"))
      (is (= ["global"] (map :sense/project (senses s))))
      (stop!))))

(deftest failing-exits-are-never-swallowed
  (let [{:keys [s fanout! stop!]} (rig)]
    (fanout! (own-completion "l4"))
    (fanout! (loop-exit "l4" "error" nil))
    (fanout! {:agent-id "l4" :event-type :failed :project-id "global" :message "Loop failed: boom"})
    (is (= [:sense/completed :sense/error :sense/error] (mapv :sense/class (senses s))))
    (stop!))
  (testing "a non-plain completion variant (max-turns) stands on its own"
    (let [{:keys [s fanout! stop!]} (rig)]
      (fanout! (own-completion "l5"))
      (fanout! (loop-exit "l5" "max-turns" nil))
      (is (= 2 (count (senses s))))
      (stop!))))

(deftest folding-respects-run-and-order
  (testing "a later run's exit is not folded into an earlier run's completion"
    (let [{:keys [s fanout! stop!]} (rig)]
      (fanout! (own-completion "l6"))
      (fanout! (loop-exit "l6" "completed" "run-a"))
      (fanout! (loop-exit "l6" "completed" "run-b"))
      (is (= [{:termination :completed :turns 32 :tool-calls 31 :run-id "run-a" :exits #{:loop-exit}}
              {:termination :completed :turns 32 :tool-calls 31 :run-id "run-b" :exits #{:loop-exit}}]
             (mapv :sense/detail (senses s))))
      (stop!)))
  (testing "an exit after a blocked sense is not folded behind it"
    (let [{:keys [s fanout! stop!]} (rig)]
      (fanout! (own-completion "l7"))
      (fanout! {:agent-id "l7" :event-type :blocked :message "need creds" :shout-id "b7"})
      (fanout! (loop-exit "l7"))
      (is (= [:sense/completed :sense/blocked :sense/completed] (mapv :sense/class (senses s))))
      (stop!)))
  (testing "a second exit of the same kind is its own sense"
    (let [{:keys [s fanout! stop!]} (rig)]
      (fanout! (loop-exit "l8"))
      (fanout! (assoc (loop-exit "l8") :timestamp 9))
      (is (= 2 (count (senses s))))
      (stop!))))

(deftest lifecycle-exit-is-pure-recognition
  (is (nil? (collect/lifecycle-exit {:agent-id "a" :event-type :completed :message "all done"})))
  (is (nil? (collect/lifecycle-exit {:agent-id "a" :event-type :error
                                     :message "bb-ling exit — variant=completed turns=1 tool-calls=0"}))
      "only a :completed shout is a fold candidate")
  (is (= {:kind :loop-exit :agent "a" :turns 3 :tool-calls 2 :variant "completed" :run "r1"}
         (collect/lifecycle-exit {:agent-id "a" :event-type "completed"
                                  :message "bb-ling exit — variant=completed turns=3 tool-calls=2 run=r1 (resumable)"})))
  (testing "kinds are data: a new lifecycle line is one entry"
    (is (= {:kind :custom :agent "a"}
           (collect/lifecycle-exit [{:kind :custom :pattern #"^finito"}]
                                   {:agent-id "a" :event-type :completed :message "finito"})))))

;; =============================================================================
;; Against the ling exit contract (hive-agent.loop.exit-signal)
;; =============================================================================

(defn- contract-exit
  "The two terminal shouts one run emits under the exit contract: the bb
   loop's own line and the headless adapter's completion line, both with
   `exit`'s signal and the same run id, stamped \"global\" by the host."
  [agent exit]
  (let [{:keys [event-type data]} (xs/exit-signal exit)
        data (assoc data :turns 5 :tool-calls 4)]
    [{:agent-id agent :event-type event-type :project-id "global" :data data
      :message (str "bb-ling exit — " (name event-type) " variant=completed turns=5 tool-calls=4"
                    " run=" (:run-id exit))}
     {:agent-id agent :event-type event-type :project-id "global" :data data
      :message (str (if (= :completed event-type) "Completed" (name event-type))
                    " turns=5 tool-calls=4")}]))

(deftest the-contract-exit-of-one-run-is-one-sense
  (testing "a clean run with no own report: both emits are ONE completed sense"
    (let [{:keys [s stored fanout! stop!]} (rig {"c1" "hive-mcp"})]
      (run! fanout! (contract-exit "c1" {:termination :completed :run-id "R1"}))
      (let [[sense :as all] (senses s)]
        (is (= 1 (count all)))
        (is (= "hive-mcp" (:sense/project sense)))
        (is (:sense/terminal? sense))
        (is (= {:termination :completed :run-id "R1" :turns 5 :tool-calls 4
                :exits #{:loop-exit :spawn-completed}}
               (:sense/detail sense))))
      (is (= 1 (count @stored)))
      (stop!)))
  (testing "the exit's own :data :project-id beats the registry and \"global\""
    (let [{:keys [s lookups fanout! stop!]} (rig {"c2" "hive-mcp"})]
      (run! fanout! (contract-exit "c2" {:termination :completed :run-id "R2"
                                         :project-id "hive-agent"}))
      (is (= ["hive-agent"] (map :sense/project (senses s))))
      (is (= [] @lookups))
      (stop!)))
  (testing "a run with its own completion shout folds both emits into it"
    (let [{:keys [s fanout! stop!]} (rig)]
      (fanout! (own-completion "c3"))
      (run! fanout! (contract-exit "c3" {:termination :completed :run-id "R3"}))
      (let [[sense :as all] (senses s)]
        (is (= 1 (count all)))
        (is (= "PR: https://gitea.example/pulls/7" (:sense/text sense)))
        (is (= "R3" (get-in sense [:sense/detail :run-id]))))
      (stop!)))
  (testing "error, truncated and evicted exits are never folded; each run is one sense"
    (doseq [[exit cls] [[{:termination :error :error "boom" :run-id "E"} :sense/error]
                        [{:termination :max-turns :run-id "T"} :sense/truncated]
                        [{:termination :aborted :killed-by :session-registry :run-id "V"} :sense/error]]]
      (let [{:keys [s fanout! stop!]} (rig)]
        (fanout! (own-completion "c4"))
        (run! fanout! (contract-exit "c4" exit))
        (is (= [:sense/completed cls] (mapv :sense/class (senses s))) (pr-str exit))
        (is (nil? (get-in (first (senses s)) [:sense/detail :exits])))
        (stop!))))
  (testing "a deliberate kill is :aborted, which is not a sense at all"
    (let [{:keys [s fanout! stop!]} (rig)]
      (run! fanout! (contract-exit "c5" {:termination :aborted :killed-by :coordinator :run-id "A"}))
      (is (= [] (senses s)))
      (stop!))))
