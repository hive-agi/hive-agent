(ns hive-agent.swarm.wave-composition-test
  "The ling-wave spawns through the backend the COMPOSITION ROOT built, not
   through the one its own lazy builder can reach.

   `hive-agent.addon/initialize!` performs that injection through two SOFT
   resolves, which return nil rather than throwing. A rename on either side
   therefore turns the injection into a silent no-op: the wave keeps working,
   on the key backend alone, and every other assertion in the suite still
   passes. These cases are what fails instead."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.ref :as ref]
            [hive-agent.provider.substrate :as sub]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-agent.swarm.mcp-tool :as mcp-tool]))

;;; ---------------------------------------------------------------- doubles

(defrecord StubRunControl [submitted]
  run/IRunSubmit
  (submit! [_ spec]
    (swap! submitted conj (:run/adapter spec))
    {:ok {:run/id (str "run-" (:run/agent-id spec))
          :run/adapter (:run/adapter spec)}})
  run/IRunObserve
  (observe-run [_ _] {:ok {:run/state :running :run/cursor {:turn 1}}})
  run/IRunCancel
  (cancel! [_ _] {:ok {:run/state :cancelled :run/cursor {:turn 1}}}))

(defn- stub-key-backend [spawned]
  (reify headless/IHeadlessBackend
    (headless-id [_] :key-stub)
    (headless-spawn! [_ ctx _] (swap! spawned conj (:id ctx)) (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ ctx _] {:slave/id (:id ctx) :slave/status :working})
    (headless-kill! [_ ctx] {:killed? true :id (:id ctx)})
    (headless-interrupt! [_ ctx] {:success? false :ling-id (:id ctx) :reason :not-supported})))

(defn- with-saved-wave
  "Run F with the process wave restored afterwards. The wave is a defonce atom
   shared with anything else running in this image."
  [f]
  (let [prior @@#'mcp-tool/wave-instance]
    (try (f) (finally (mcp-tool/set-wave! prior)))))

;;; ------------------------------------------------------- the injection seam

(deftest the-composition-root-can-reach-both-injection-symbols
  (testing "addon.clj resolves these softly; a rename degrades to key-only silently"
    (is (some? (requiring-resolve 'hive-agent.swarm.ling-wave/->ling-wave)))
    (is (some? (requiring-resolve 'hive-agent.swarm.mcp-tool/set-wave!)))))

(deftest an-injected-wave-wins-over-the-lazy-default
  (with-saved-wave
    (fn []
      (let [injected (reify lw/ILingWave
                       (launch! [_ _] {:ok :injected})
                       (wave-status [_ _] {:ok :injected})
                       (wave-collect! [_ _ _] {:ok :injected})
                       (wave-kill! [_ _] {:ok :injected}))]
        (mcp-tool/set-wave! injected)
        (is (identical? injected (#'mcp-tool/wave))
            "build-default-wave must not be consulted once the root has injected")))))

;;; ------------------------------------------------- what the root injects

(deftest the-wave-accepts-the-composed-router-and-routes-by-substrate
  (let [spawned   (atom [])
        submitted (atom [])
        key-b     (stub-key-backend spawned)
        composed  (sub/compose-wave-backend key-b (->StubRunControl submitted))]
    (testing "with a run-control present the root builds a router, not the key backend"
      (is (not (identical? key-b composed))))
    (let [wave (lw/->ling-wave composed)]
      (try
        (let [b (:backend wave)]
          (headless/headless-spawn!
           b {:id "o" :provider :claude
              :provider/ref (ref/->ref :anthropic :substrate/oauth)} {:task "t"})
          (headless/headless-spawn!
           b {:id "k" :provider :groq
              :provider/ref (ref/->ref :groq :substrate/key)} {:task "t"})
          (is (= [:claude] @submitted)
              "the oauth member is billed to the subscription")
          (is (= ["k"] @spawned)
              "and only the key member reaches the metered backend"))
        (finally (lw/dispose! wave))))))

(deftest without-a-run-control-the-root-injects-exactly-the-key-backend
  ;; Teeth: a host with no subscriptions must behave as it did before the pair
  ;; addressing existed. compose-wave-backend returning a router here would
  ;; route every member through a nil oauth half.
  (let [key-b (stub-key-backend (atom []))]
    (is (identical? key-b (sub/compose-wave-backend key-b nil)))))
