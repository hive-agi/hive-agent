(ns hive-agent.provider.substrate-routing-test
  "A provider is [vendor substrate]. These cases hold the two properties that
   decide what a wave is billed against: an explicit substrate is never
   substituted, and both substrates answer the wave in one vocabulary."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.ref :as ref]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.resolve :as pres]
            [hive-agent.provider.substrate :as sub]
            [hive-agent.provider.wave :as pwave]
            [hive-agent.provider.vendors :as vendors]))

(def subscriptions
  "Two CLI subscriptions, each a route source of its table vendor."
  {:archive-directory "/tmp/archive"
   :providers {:claude {:binary "/n/claude"}
               :kimi   {:binary "/n/kimi"}}})

(def key-vendors [:anthropic :groq :moonshot])

(def t vendors/seed-table)

(def catalog (cat/catalog {:table t :subscriptions subscriptions :key-vendors key-vendors}))

(defn- resolve1 [x] (pres/resolve-provider t catalog x))

;;; ---------------------------------------------------------------- addressing

(deftest a-vendor-is-reachable-on-both-substrates-under-one-name
  (doseq [v [:anthropic :moonshot]]
    (testing (str v ": the pair addresses both substrates")
      (is (= #{:substrate/oauth :substrate/key} (cat/substrates-for catalog v))))))

(deftest a-subscription-launches-under-its-table-source
  (testing "the table, not the config, says which vendor a subscription serves"
    (is (= :claude (cat/source catalog (ref/->ref :anthropic :substrate/oauth))))
    (is (= :kimi (cat/source catalog (ref/->ref :moonshot :substrate/oauth))))
    (is (empty? (cat/substrates-for
                 (cat/catalog {:table t :subscriptions {:providers {:glass {}}}})
                 :glass))
        "a subscription no table vendor routes through is not runnable")))

(deftest a-bare-name-takes-its-vendors-oauth-route
  (is (= [:anthropic :substrate/oauth] (ref/render (:ok (resolve1 :claude)))))
  (is (= [:anthropic :substrate/oauth] (ref/render (:ok (resolve1 :anthropic))))
      "a bare vendor name is OAuth by default; its key needs auth=api-key")
  (is (= [:anthropic :substrate/key]
         (ref/render (:ok (pres/resolve-provider t catalog {:provider :anthropic :auth :api-key})))))
  (is (= [:groq :substrate/key] (ref/render (:ok (resolve1 :groq))))
      "a named key-only vendor runs on its key"))

;;; ------------------------------------------------------------------ billing

(deftest an-explicit-substrate-is-refused-never-substituted
  (testing "asking for oauth where there is none must not fall back to a paid key"
    (let [res (resolve1 [:groq :oauth])]
      (is (= :route/substrate-unavailable (:error res)))
      (is (= [:substrate/key] (:reachable res)))
      (is (nil? (:ok res))))))

(deftest any-takes-the-vendors-oauth-preference
  (is (= [:anthropic :substrate/oauth] (ref/render (:ok (resolve1 [:anthropic :any])))))
  (is (= [:groq :substrate/key] (ref/render (:ok (resolve1 [:groq :any])))))
  (is (= :route/substrate-unavailable
         (:error (pres/resolve-provider
                  t (cat/catalog {:table t :key-vendors key-vendors}) [:anthropic :any])))
      "with no OAuth route reachable an unpinned request is refused, never keyed"))

(deftest the-preference-is-table-data-and-actually-decides
  ;; Teeth: reversing a vendor's :oauth-preference must move the choice.
  (let [direct  (cat/catalog {:table t :subscriptions subscriptions :key-vendors key-vendors
                              :direct-oauth-providers #{:anthropic}})
        flipped (assoc-in t [:anthropic :oauth-preference]
                          [:substrate/oauth :substrate/oauth-direct])]
    (is (= [:anthropic :substrate/oauth-direct]
           (ref/render (:ok (pres/resolve-provider t direct [:anthropic :any])))))
    (is (= [:anthropic :substrate/oauth]
           (ref/render (:ok (pres/resolve-provider flipped direct [:anthropic :any])))))))

(deftest an-unroutable-member-is-named-before-any-member-spawns
  (let [res (pwave/resolve-members
             [{:provider :groq} {:provider [:groq :oauth]}] t catalog)]
    (is (= :wave/unroutable-member (:error res)))
    (is (= 1 (:member-index res)))))

;;; -------------------------------------------------------------- conformance

(defrecord StubRunControl [submitted state]
  run/IRunSubmit
  (submit! [_ spec]
    (swap! submitted conj (:run/adapter spec))
    {:ok {:run/id (str "run-" (:run/agent-id spec))
          :run/adapter (:run/adapter spec)
          :run/transcript-ref {:transcript/agent-id (:run/agent-id spec)}}})
  run/IRunObserve
  (observe-run [_ _] {:ok {:run/state @state :run/cursor {:turn 1}}})
  run/IRunCancel
  (cancel! [_ _] {:ok {:run/state :cancelled :run/cursor {:turn 1}}}))

(defn- stub-key-backend []
  (reify headless/IHeadlessBackend
    (headless-id [_] :key-stub)
    (headless-spawn! [_ ctx _] (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ ctx _] {:slave/id (:id ctx) :slave/status :working})
    (headless-kill! [_ ctx] {:killed? true :id (:id ctx)})
    (headless-interrupt! [_ ctx] {:success? false :ling-id (:id ctx) :reason :not-supported})))

(deftest every-run-state-maps-into-the-wave-status-vocabulary
  (testing "the wave reads :slave/status; an unmapped run state would read as nil
            and the member would hang as neither running nor finished"
    (doseq [s [:queued :running :succeeded :failed :cancelled]]
      (is (some? (get sub/state->slave-status s)) (str s " must map")))))

(deftest both-substrates-answer-the-wave-in-one-vocabulary
  (doseq [s [:running :succeeded :failed :cancelled]]
    (let [rc     (->StubRunControl (atom []) (atom s))
          oauth  (sub/oauth-backend rc :provider)
          router (sub/substrate-router
                  {:substrate/oauth oauth :substrate/key (stub-key-backend)}
                  :provider/ref)
          member (fn [id r] {:id id :provider :claude :provider/ref r})
          o      (member "o" (ref/->ref :anthropic :substrate/oauth))
          k      (member "k" (ref/->ref :groq :substrate/key))]
      (headless/headless-spawn! router o {:task "t"})
      (headless/headless-spawn! router k {:task "t"})
      (testing (str "run state " s)
        (is (= (get sub/state->slave-status s)
               (:slave/status (headless/headless-status router {:id "o"} nil))))
        (is (keyword? (:slave/status (headless/headless-status router {:id "k"} nil))))))))

(deftest a-member-submits-under-the-subscription-its-ref-resolved-to
  (let [submitted (atom [])
        rc        (->StubRunControl submitted (atom :running))
        router    (sub/substrate-router
                   {:substrate/oauth (sub/oauth-backend rc :provider)
                    :substrate/key   (stub-key-backend)}
                   :provider/ref)
        members   (:ok (pwave/resolve-members
                        [{:provider [:anthropic :any]} {:provider [:kimi :oauth]}
                         {:provider :groq}]
                        t catalog))]
    (doseq [[i m] (map-indexed vector members)]
      (headless/headless-spawn! router (assoc m :id (str "m" i)) {:task "t"}))
    (is (= [:claude :kimi] @submitted)
        "only the oauth members reach run-control, each under its own subscription")
    (is (= {:substrate/oauth 2 :substrate/key 1} (pwave/substrate-tally members)))))

(deftest direct-api-oauth-is-not-the-cli-or-key-substrate
  (let [cat (cat/catalog {:table t
                          :subscriptions subscriptions
                          :key-vendors [:chatgpt :groq]
                          :direct-oauth-providers #{:chatgpt :anthropic :kimi}})
        members (:ok (pwave/resolve-members
                      [{:provider :chatgpt} {:provider :groq}]
                      t cat))]
    (is (= #{:substrate/oauth-direct} (cat/substrates-for cat :openai)))
    (is (= [:openai :substrate/oauth-direct :chatgpt]
           [(get-in (first members) [:provider/ref :provider/vendor])
            (get-in (first members) [:provider/ref :provider/substrate])
            (:provider (first members))])
        "the canonical vendor routes, the flat source launches")
    (is (= :substrate/key
           (get-in (second members) [:provider/ref :provider/substrate])))
    (is (= {:substrate/oauth-direct 1 :substrate/key 1}
           (pwave/substrate-tally members)))
    (is (= :route/substrate-unavailable
           (:error (pres/resolve-provider t cat [:chatgpt :key]))))
    (is (= :substrate/oauth-direct
           (get-in (:ok (pres/resolve-provider t cat :claude))
                   [:provider/substrate]))
        "direct OAuth comes before the CLI: the CLI exposes no hive tools")))

(deftest a-missing-substrate-backend-refuses-rather-than-billing-the-other
  (let [router (sub/substrate-router {:substrate/key (stub-key-backend)} :provider/ref)
        ex     (try (headless/headless-spawn!
                     router
                     {:id "m" :provider/ref (ref/->ref :anthropic :substrate/oauth)}
                     {:task "t"})
                    nil
                    (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :substrate/oauth (:substrate ex)))
    (is (= [:substrate/key] (:available ex)))))

(deftest an-unrouted-ctx-is-refused-not-billed-to-a-key
  ;; Supersedes the 2026-09-20 key default: every door now routes first (the
  ;; wave resolves its members, the host's single-ling door is
  ;; provider.wave/single-ling-backend), so a ctx with no ref skipped routing.
  (let [bare {:id "single" :provider :groq}
        e    (try (sub/ctx-ref bare) nil (catch clojure.lang.ExceptionInfo e e))]
    (is (= :route/unresolved (:error (ex-data e))))
    (is (= "single" (:id (ex-data e)))))
  (testing "and a ctx that DOES carry a ref keeps it"
    (let [resolved {:id "m" :provider :claude
                    :provider/ref (ref/->ref :anthropic :substrate/oauth)}]
      (is (= [:anthropic :substrate/oauth] (ref/render (sub/ctx-ref resolved))))))
  (testing "status and kill of a session the router never spawned ask the key backend"
    (let [router (sub/substrate-router {:substrate/key (stub-key-backend)} sub/ctx-ref)]
      (is (= :working (:slave/status (headless/headless-status router {:id "ghost"} nil))))
      (is (:killed? (headless/headless-kill! router {:id "ghost"}))))))
