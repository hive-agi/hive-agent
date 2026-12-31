;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.swarm.wave-substrate-launch-test
  "Every assertion here enters through `ling-wave/launch!`.

   That is the whole point of the namespace. `provider.wave/resolve-members`
   was correct, tested and live-probed while having ZERO production callers:
   two tests and a dev probe called it directly, so the resolver passed and
   the product still routed every member to the metered key substrate. A test
   that enters at the resolver cannot see the wiring; a test that enters at
   launch! cannot avoid it.

   The wave is built with `provider.wave/substrate-opts`, the same builder the
   composition root in hive-agent.addon uses, so a change that breaks the
   product's construction breaks this suite too."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.substrate :as sub]
            [hive-agent.provider.wave :as pwave]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-agent.provider.vendors :as vendors]))

;; ---------------------------------------------------------------- the fixture

(def subscriptions
  "One mounted subscription. :claude is the flat name it launches under and
   :anthropic is the vendor it serves, which is what makes the two spellings
   below two names for one destination."
  {:archive-directory "/tmp/wave-substrate-launch-test"
   :providers         {:claude {:binary "/nonexistent/claude"}}})

(def key-vendors
  "Vendors the API-key router can reach. :groq is here on purpose: it is
   key-only, so [:groq :oauth] is a vendor the host knows on a substrate it
   cannot reach — the case that must be REFUSED rather than substituted."
  [:anthropic :groq])

(def t vendors/seed-table)

(def catalog (cat/catalog {:table t :subscriptions subscriptions :key-vendors key-vendors}))

(defrecord StubRunControl [submitted]
  run/IRunSubmit
  (submit! [_ spec]
    (swap! submitted conj (:run/adapter spec))
    {:ok {:run/id (str "run-" (:run/agent-id spec)) :run/adapter (:run/adapter spec)}})
  run/IRunContinue
  (continue! [_ parent _spec] {:ok parent})
  run/IRunObserve
  (observe-run [_ _] {:ok {:run/state :running :run/cursor {:turn 1}}})
  run/IRunCancel
  (cancel! [_ _] {:ok {:run/state :cancelled :run/cursor {:turn 1}}}))

(defn- stub-key-backend
  "Records every ctx the METERED substrate is asked to run. A member arriving
   here that asked for a subscription is the defect, so this recorder is the
   negative half of every assertion below."
  [spawned]
  (reify headless/IHeadlessBackend
    (headless-id [_] :key-stub)
    (headless-spawn! [_ ctx _] (swap! spawned conj (:provider ctx)) (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ ctx _] {:slave/id (:id ctx) :slave/status :working})
    (headless-kill! [_ ctx] {:killed? true :id (:id ctx)})
    (headless-interrupt! [_ ctx] {:success? false :ling-id (:id ctx) :reason :not-supported})))

(defn- with-wave
  "Run `f` over a wave built the way the composition root builds one, and
   restore the completion-sink handlers it installed.

   `opts` nil is the addon-less construction: no resolution, no injected
   universe. That arm is what the product did before this was wired."
  [opts f]
  (let [submitted (atom [])
        metered   (atom [])
        rc        (->StubRunControl submitted)
        composed  (sub/compose-wave-backend (stub-key-backend metered) rc)
        wave      (lw/->ling-wave composed opts)]
    (try
      (f wave {:submitted submitted :metered metered})
      (finally (lw/dispose! wave)))))

(defn- opts [] (pwave/substrate-opts t catalog))

(defn- launch-error
  "The ex-data of the refusal `launch!` throws, or nil if it did not throw."
  [wave spec]
  (try (do (lw/launch! wave spec) nil)
       (catch clojure.lang.ExceptionInfo e (ex-data e))))

;; ------------------------------------------------------------- the acceptance

(deftest a-flat-subscription-name-launches-on-the-subscription
  (with-wave (opts)
    (fn [wave {:keys [submitted metered]}]
      (lw/launch! wave {:task "ping" :providers [{:provider :claude}]})
      (testing "the run reached the subscription, under its own flat name"
        (is (= [:claude] @submitted)))
      (testing "and never touched the metered key substrate"
        (is (= [] @metered))))))

(deftest the-pair-spelling-is-admitted-by-the-gate-and-reaches-the-same-place
  (with-wave (opts)
    (fn [wave {:keys [submitted metered]}]
      (testing "[:anthropic :oauth] was refused as :wave/unknown-provider before
                the gate learned to judge the vendor rather than the raw value"
        (is (nil? (launch-error wave {:task "ping"
                                      :providers [{:provider [:anthropic :oauth]}]}))))
      (is (= [:claude] @submitted) "same destination as the flat name")
      (is (= [] @metered)))))

(deftest an-unreachable-substrate-is-refused-and-nothing-spawns
  (with-wave (opts)
    (fn [wave {:keys [submitted metered]}]
      (let [err (launch-error wave {:task "ping" :providers [{:provider [:groq :oauth]}]})]
        (testing "the vendor is known, so the gate lets it through to the resolver"
          (is (some? err) "launch! must refuse, not proceed")
          (is (= :wave/unroutable-member (:error err))))
        (testing "and the refusal names the substrate, not a vague unknown name"
          (is (= :route/substrate-unavailable (:cause err)))
          (is (= 0 (:member-index err))))
        (testing "refused BEFORE any member spawned: the whole reason resolution
                  belongs above the spawn loop rather than inside it"
          (is (= [] @submitted))
          (is (= [] @metered)))))))

(deftest a-key-backed-member-still-goes-to-the-key-substrate
  ;; Teeth: without this, a router that sent EVERYTHING to the subscription
  ;; would pass every assertion above.
  (with-wave (opts)
    (fn [wave {:keys [submitted metered]}]
      (lw/launch! wave {:task "ping" :providers [{:provider :groq}]})
      (is (= [] @submitted))
      (is (= [:groq] @metered)))))

(deftest direct-api-oauth-wave-member-has-its-own-substrate
  (let [cat (cat/catalog {:table t
                          :subscriptions subscriptions
                          :key-vendors [:chatgpt :groq]
                          :direct-oauth-providers #{:chatgpt}})
        opts (pwave/substrate-opts t cat)
        submitted (atom [])
        metered (atom [])
        rc (->StubRunControl submitted)
        backend (sub/compose-wave-backend (stub-key-backend metered) rc true)
        wave (lw/->ling-wave backend opts)]
    (try
      (let [handle (lw/launch! wave {:task "ping" :providers [{:provider :chatgpt}
                                                              {:provider :groq}]})]
        (is (= {:substrate/oauth-direct 1 :substrate/key 1}
               (pwave/substrate-tally (:members handle))))
        (is (= [] @submitted) "direct API OAuth never invokes the CLI runtime")
        (is (= [:chatgpt :groq] @metered)
            "direct OAuth uses the request-FSM loop; ordinary Groq remains keyed"))
      (is (= :wave/unroutable-member
             (:error (launch-error wave {:task "ping"
                                         :providers [{:provider [:chatgpt :key]}]})))
          "an explicit fake key-backed ChatGPT cannot bypass the OAuth route")
      (finally (lw/dispose! wave)))))

(deftest without-the-injected-universe-a-subscription-name-is-not-even-routable
  ;; The state the product was in. The wave built with no substrate-opts
  ;; validates against the planner's own default set and resolves nothing, so
  ;; a subscription member cannot reach the subscription through it. This arm
  ;; is what makes the arms above evidence that the INJECTION does the work,
  ;; rather than evidence that the stubs are agreeable.
  (with-wave nil
    (fn [wave {:keys [submitted]}]
      (let [err (launch-error wave {:task "ping" :providers [{:provider :claude}]})]
        (is (some? err) "a wave with no injected universe must not route :claude")
        (is (= [] @submitted) "and must not reach the subscription")))))

(deftest the-members-task-reaches-the-subscription-exactly-once
  ;; A wave spawns every member FIRST and hands each its task on dispatch,
  ;; because the key substrate it was built against creates a loop and feeds
  ;; it separately. A RunSpec requires :run/task, so the task-less spawn was
  ;; refused as :run/invalid-coordinate — measured live 2026-09-20, after
  ;; routing was fixed and before this was. Routing a member correctly and
  ;; then submitting nothing is not a working path.
  (let [submitted (atom [])
        tasks     (atom [])
        rc        (reify
                    run/IRunSubmit
                    (submit! [_ spec]
                      (swap! submitted conj (:run/adapter spec))
                      (swap! tasks conj (:run/task spec))
                      {:ok {:run/id "r1" :run/adapter (:run/adapter spec)}})
                    run/IRunContinue
                    (continue! [_ parent spec]
                      (swap! tasks conj (:run/task spec))
                      {:ok parent})
                    run/IRunObserve
                    (observe-run [_ _] {:ok {:run/state :running :run/cursor {:turn 1}}})
                    run/IRunCancel
                    (cancel! [_ _] {:ok {:run/state :cancelled :run/cursor {:turn 1}}}))
        composed  (sub/compose-wave-backend (stub-key-backend (atom [])) rc)
        wave      (lw/->ling-wave composed (opts))]
    (try
      (lw/launch! wave {:task "audit the thing" :providers [{:provider :claude}]})
      (is (= [:claude] @submitted) "exactly one run opened, on the subscription")
      (testing "and it opened with the member's actual task, not nil"
        (is (= ["audit the thing"] (vec (distinct @tasks))))
        (is (not-any? nil? @tasks)
            "a nil :run/task is what RunSpec refuses as :run/invalid-coordinate"))
      (finally (lw/dispose! wave)))))
