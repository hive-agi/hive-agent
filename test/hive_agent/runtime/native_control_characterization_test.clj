(ns hive-agent.runtime.native-control-characterization-test
  "Characterization of start-owned!'s admission and worker-boundary contract."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.catchup.persona-lens :as persona]
            [hive-agent.ports.run-control :as run]
            [hive-agent.runtime.checkpoint :as checkpoint]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.native-control-test :as fixture]
            [hive-agent.runtime.worker :as worker]))

(defn- store-factory [_]
  {:ok (fixture/->StoreStub (atom []) (atom false) (promise)
                           (doto (promise) (deliver true)) false)})

(defrecord RecordingDriver [events gate]
  worker/INativeExecution
  (execute! [_ run-id task _ _]
    (swap! events conj [:execute run-id task])
    @gate
    {:state :succeeded}))

(defrecord ConfiguredDriver [events gate model max-turns selection-events]
  worker/INativeExecution
  (execute! [_ run-id task _ _]
    (swap! events conj [:execute run-id task model max-turns])
    @gate
    {:state :succeeded})
  worker/IModelSelection
  (select-model [_ selected]
    (->ConfiguredDriver events gate selected max-turns selection-events))
  worker/ITurnLimit
  (limit-turns [_ limit]
    (swap! selection-events conj [:max-turns limit])
    (->ConfiguredDriver events gate model limit selection-events)))

(defrecord ConfigurableDriver [events gate selection-events]
  worker/INativeExecution
  (execute! [_ run-id task _ _]
    (swap! events conj [:execute run-id task])
    @gate
    {:state :succeeded})
  worker/IModelSelection
  (select-model [_ model]
    (swap! selection-events conj [:model model])
    (->ConfiguredDriver events gate model nil selection-events))
  worker/ITurnLimit
  (limit-turns [_ max-turns]
    (swap! selection-events conj [:max-turns max-turns])
    (->ConfiguredDriver events gate nil max-turns selection-events)))

(defrecord SessionDriver [events gate]
  worker/INativeExecution
  (execute! [_ _ _ _ _]
    (throw (ex-info "A continuation must use its native session." {})))
  worker/INativeSessionExecution
  (execute-session! [_ run-id task native-session _ _]
    (swap! events conj [:execute-session run-id task native-session])
    @gate
    {:state :succeeded :native-session "child-session"}))

(defrecord RefusingConfigurationDriver [events]
  worker/INativeExecution
  (execute! [_ _ _ _ _]
    (throw (ex-info "The refusing configuration must not execute." {})))
  worker/IModelSelection
  (select-model [_ model]
    (swap! events conj [:model model])
    (throw (ex-info "Model selection failed." {:model model}))))

(defrecord RecordingCheckpoint [events completions claims]
  checkpoint/IRunCheckpoint
  (save! [_ agent-id completion]
    (swap! events conj [:save agent-id completion])
    (swap! completions assoc agent-id completion)
    {:ok nil})
  (read-completion [_ agent-id]
    (swap! events conj [:read agent-id])
    {:ok (get @completions agent-id)})
  checkpoint/IRunSuccessor
  (claim-successor! [_ parent child-agent-id]
    (let [parent-id (:run/id parent)]
      (swap! events conj [:claim parent-id child-agent-id])
      (if (contains? @claims parent-id)
        {:error :run/already-claimed}
        (do (swap! claims conj parent-id)
            {:ok "parent-session"})))))

(defn- open-gate [] (doto (promise) (deliver true)))

(defn- context
  ([driver] (context driver nil))
  ([driver checkpoint]
   {:adapter :stub
    :driver driver
    :store-factory store-factory
    :runs (atom {})
    :stopped (atom false)
    :checkpoint checkpoint}))

(defn- spec [agent-id]
  {:run/adapter :stub :run/agent-id agent-id :run/task "hello"})

(defn- parent-handle [run-id agent-id]
  {:run/id run-id
   :run/adapter :stub
   :run/transcript-ref {:agent-id agent-id :cursor {:turn 0}}})

(deftest admission-refusals-have-no-worker-effects
  (let [events (atom [])
        checkpoint (->RecordingCheckpoint (atom []) (atom {}) (atom #{}))
        ctx (context (->RecordingDriver events (open-gate)) checkpoint)]
    (doseq [[label run-spec parent expected]
            [["unknown top-level key"
              (assoc (spec "refusal") :run/resume-from {:turn 1}) nil
              :run/unsupported-spec]
             ["nil optional limits"
              (assoc (spec "refusal") :run/limits nil) nil
              :run/unsupported-spec]
             ["unknown limits key"
              (assoc-in (spec "refusal") [:run/limits :other] 1) nil
              :run/unsupported-spec]
             ["present nil model"
              (assoc-in (spec "refusal") [:run/opts :model] nil) nil
              :run/unsupported-spec]
             ["parent adapter mismatch"
              (spec "refusal") (assoc (parent-handle "parent" "parent") :run/adapter :other)
              :run/continuation-unavailable]
             ["invalid parent"
              (spec "refusal") {:run/id "not-a-handle"}
              :run/continuation-unavailable]
             ["invalid spec outranks continuation"
              (assoc (spec "refusal") :run/opts nil) {:run/id "not-a-handle"}
              :run/unsupported-spec]]]
      (testing label
        (is (= expected (:error (native/start-owned! ctx run-spec parent))))))
    (is (= :run/unsupported-spec
           (:error (native/start-owned! (assoc ctx :checkpoint nil)
                                        (assoc-in (spec "refusal") [:run/opts :persona] {})
                                        nil))))
    (is (empty? @events))
    (is (empty? @(:runs ctx)))))

(deftest driver-capability-refusals-follow-spec-validation
  (let [plain-events (atom [])
        plain (->RecordingDriver plain-events (open-gate))
        model-spec (assoc-in (spec "capabilities") [:run/opts :model] "model-1")
        limit-spec (assoc-in (spec "capabilities") [:run/limits :max-turns] 2)]
    (is (= :run/model-unsupported
           (:error (native/start-owned! (context plain) model-spec nil))))
    (is (= :run/turn-limit-unsupported
           (:error (native/start-owned! (context plain) limit-spec nil))))
    (let [events (atom [])
          session (->SessionDriver events (open-gate))
          parent (parent-handle "parent" "parent")]
      (is (= :run/continuation-unavailable
             (:error (native/start-owned! (context session)
                                          model-spec
                                          (assoc parent :run/adapter :other)))))
      (is (empty? @events)))
    (is (empty? @plain-events))))

(deftest stopped-outranks-ownership-and-neither-claims-nor-starts
  (let [events (atom [])
        claims (atom #{})
        checkpoint (->RecordingCheckpoint events (atom {}) claims)
        ctx (context (->SessionDriver events (open-gate)) checkpoint)
        run-spec (spec "occupied")
        handle (parent-handle "existing" "occupied")
        status (atom {:run/state :running :run/cursor {:turn 0}})]
    (reset! (:runs ctx) {"existing" {:handle handle :status status}})
    (is (= :run/agent-already-owned
           (:error (native/start-owned! ctx run-spec nil))))
    (reset! (:stopped ctx) true)
    (is (= :run/stopped (:error (native/start-owned! ctx run-spec nil))))
    (reset! status {:run/state :succeeded :run/cursor {:turn 0}})
    (is (= :run/stopped (:error (native/start-owned! ctx run-spec nil))))
    (is (empty? @events))
    (is (= #{} @claims))))

(deftest explicit-options-reach-the-worker-and-completion-preserves-key-presence
  (let [agent-id "characterization-options"
        events (atom [])
        gate (promise)
        saves (atom [])
        completions (atom {})
        checkpoint (reify checkpoint/IRunCheckpoint
                     (save! [_ id completion]
                       (swap! saves conj [id completion])
                       {:ok nil})
                     (read-completion [_ _] {:error :run/not-found}))
        ctx (context (->ConfigurableDriver events gate (atom [])) checkpoint)
        run-spec (-> (spec agent-id)
                     (assoc-in [:run/opts :model] "model-1")
                     (assoc-in [:run/limits :max-turns] 3))]
    (try
      (let [result (native/start-owned! ctx run-spec nil)
            handle (:ok result)]
        (is (= #{:ok} (set (keys result))))
        (is (= #{:run/id :run/adapter :run/transcript-ref} (set (keys handle))))
        (is (= {:agent-id agent-id :cursor {:turn 0}}
               (:run/transcript-ref handle)))
        (is (= [[:model "model-1"] [:max-turns 3]] @(:selection-events (:driver ctx))))
        (deliver gate true)
        (is (= :succeeded (get-in (deref (:done (get @(:runs ctx) (:run/id handle))) 1000 {:error ::timeout}) [:ok :run/state])))
        (let [[event run-id task model max-turns] (first (filter #(= :execute (first %)) @events))]
          (is (= :execute event))
          (is (= (:run/id handle) run-id))
          (is (= "hello" task))
          (is (= "model-1" model))
          (is (= 3 max-turns)))
        (let [[saved-id completion] (first @saves)]
          (is (= agent-id saved-id))
          (is (= handle (:handle completion)))
          (is (= :succeeded (get-in completion [:status :run/state])))
          (is (not (contains? completion :persona)))
          (is (not (contains? completion :native-session)))))
      (finally
        (deliver gate true)
        (swap! persona/registry dissoc agent-id)))))

(deftest max-turns-without-model-reaches-the-configured-worker
  (let [events (atom [])
        selection-events (atom [])
        gate (open-gate)
        ctx (context (->ConfigurableDriver events gate selection-events))
        run-spec (assoc-in (spec "characterization-turn-limit")
                           [:run/limits :max-turns] 4)
        handle (:ok (native/start-owned! ctx run-spec nil))
        done (deref (:done (get @(:runs ctx) (:run/id handle)))
                    1000 {:error ::timeout})]
    (is (= :succeeded (get-in done [:ok :run/state])))
    (is (= [[:max-turns 4]] @selection-events))
    (is (= [[:execute (:run/id handle) "hello" nil 4]] @events))))

(deftest continuation-inherits-persona-before-starting-and-saves-native-session
  (let [parent-agent "characterization-parent"
        child-agent "characterization-child"
        saved-persona {:priority-tags ["focus"] :source "persona"}
        events (atom [])
        gate (promise)
        completions (atom {parent-agent {:persona saved-persona}})
        checkpoint (->RecordingCheckpoint events completions (atom #{}))
        ctx (context (->SessionDriver events gate) checkpoint)
        parent (parent-handle "parent-run" parent-agent)]
    (try
      (let [handle (:ok (native/start-owned! ctx (spec child-agent) parent))
            run-id (:run/id handle)
            lens (get @persona/registry child-agent)]
        (is (string? run-id))
        (is (= [[:claim "parent-run" child-agent] [:read parent-agent]]
               (filterv #(#{:claim :read} (first %)) @events)))
        (is (= #{"focus"} (:priority-tags lens)))
        (is (= :persona (:source lens)))
        (is (= lens (get @persona/registry run-id)))
        (deliver gate true)
        (is (= :succeeded (get-in (deref (:done (get @(:runs ctx) (:run/id handle))) 1000 {:error ::timeout}) [:ok :run/state])))
        (let [execution (first (filter #(= :execute-session (first %)) @events))]
          (is (= [run-id "hello" "parent-session"] (subvec execution 1 4))))
        (let [completion (get @completions child-agent)]
          (is (= handle (:handle completion)))
          (is (= lens (:persona completion)))
          (is (= "child-session" (:native-session completion)))))
      (finally
        (deliver gate true)
        (swap! persona/registry dissoc child-agent)
        (when-let [run-id (some (fn [[event id & _]] (when (= :execute-session event) id)) @events)]
          (swap! persona/registry dissoc run-id))))))

(deftest duplicate-claim-is-returned-without-reading-or-starting
  (let [events (atom [])
        checkpoint (->RecordingCheckpoint events (atom {}) (atom #{"parent-run"}))
        ctx (context (->SessionDriver events (open-gate)) checkpoint)
        result (native/start-owned! ctx (spec "duplicate-child")
                                    (parent-handle "parent-run" "parent"))]
    (is (= {:error :run/already-claimed} result))
    (is (= [[:claim "parent-run" "duplicate-child"]] @events))
    (is (empty? @(:runs ctx)))))

(deftest failed-driver-configuration-unregisters-both-persona-lenses
  (let [agent-id "characterization-configuration-failure"
        events (atom [])
        ctx (context (->RefusingConfigurationDriver events))
        run-spec (-> (spec agent-id)
                     (assoc-in [:run/opts :model] "bad-model")
                     (assoc-in [:run/opts :persona] {:source "persona"}))
        checkpoint (reify checkpoint/IRunCheckpoint
                     (save! [_ _ _] {:ok nil})
                     (read-completion [_ _] {:error :run/not-found}))
        ctx (assoc ctx :checkpoint checkpoint)
        registry-keys-before (set (keys @persona/registry))]
    (is (thrown? clojure.lang.ExceptionInfo
                 (native/start-owned! ctx run-spec nil)))
    (is (= [[:model "bad-model"]] @events))
    (is (= registry-keys-before (set (keys @persona/registry)))
        "neither the agent-id nor generated run-id lens leaks")
    (is (empty? @(:runs ctx)))
    (swap! persona/registry dissoc agent-id)))
