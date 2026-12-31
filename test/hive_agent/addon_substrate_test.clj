(ns hive-agent.addon-substrate-test
  "The composition root routes every host spawn: the single-ling door the
   addon registers runs a ctx on its vendor's OAuth subscription unless the
   ctx names a key-only vendor, and refuses one it cannot route before
   anything spawns."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as addon-proto]
            [hive-spi.addon.headless :as headless]
            [hive-agent.addon :as addon]
            [hive-agent.runtime.subscriptions :as subscriptions]
            [hive-agent.runtime.composed :as composed]
            [hive-agent.llm.router :as router]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.wave :as pwave]
            [hive-agent.provider.substrate :as substrate]
            [hive-agent.provider.catalog :as catalog]
            [hive-agent.provider.vendors :as vendors]))

(defn- recording-backend
  "IHeadlessBackend that records every spawn ctx and its opts."
  [seen]
  (reify headless/IHeadlessBackend
    (headless-id [_] :key)
    (headless-spawn! [_ ctx opts] (swap! seen conj [ctx opts]) (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ _] nil)
    (headless-interrupt! [_ _] nil)))

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(deftest the-mounted-addon-routes-host-spawns-onto-oauth
  ;; The composition root reaches its host through private soft resolution
  ;; (rr / call!), so this mount test redefines those seams, as it always has.
  (let [seen       (atom [])
        submitted  (atom [])
        registered (atom nil)
        control    (reify run/IRunSubmit
                     (submit! [_ spec]
                       (swap! submitted conj [(:run/adapter spec) (get-in spec [:run/opts :model])])
                       {:ok {:run/id (str "run-" (:run/agent-id spec))
                             :run/adapter (:run/adapter spec)}}))
        settings   {:archive-directory "/tmp/test" :providers {:codex {} :claude {}}}]
    (with-redefs [subscriptions/configured-runtime (fn [_] {:ports {}})
                  subscriptions/configuration (fn [_] settings)
                  composed/extensions (fn [_] {:ag/run-control (fn [] control)})
                  router/known-provider-keys (fn [] [:groq])
                  hive-agent.addon/rr (fn [sym]
                                        (case sym
                                          hive-agent.loop.headless-adapter/make-bb-backend
                                          (fn [] (recording-backend seen))
                                          nil))
                  hive-agent.addon/call! (fn [sym & args]
                                           (when (= sym 'hive-mcp.agent.ling.headless-registry/register-headless!)
                                             (reset! registered (second args))
                                             {:registered? true}))]
      (let [instance (addon/->addon)]
        (try
          (is (:success? (addon-proto/initialize! instance {})))
          (is (some? @registered))
          (doseq [[id provider model] [["one" :codex "chatgpt"]
                                       ["two" :claude "claude-opus"]
                                       ["three" :groq "groq-model"]]]
            (headless/headless-spawn! @registered
                                      {:id id :provider provider :model model}
                                      {:task "ping" :api-key "host-injected"}))
          (headless/headless-spawn! @registered
                                    {:id "cli" :provider "codex:oauth" :model "chatgpt"}
                                    {:task "ping"})
          (testing "subscription names take their vendor's direct OAuth route"
            (is (= [[:chatgpt (:default-model (vendors/route-entry vendors/seed-table :openai :substrate/oauth-direct)) :oauth] [:anthropic "claude-opus" :oauth]
                    [:groq "groq-model" :api-key]]
                   (mapv (fn [[c _]] [(:provider c) (:model c) (:auth-mode c)]) @seen))))
          (testing "the host's key injection reaches only the key-only vendor"
            (is (= [nil nil "host-injected"] (mapv (fn [[_ o]] (:api-key o)) @seen))))
          (testing "a pin to the CLI runs on the subscription under its native model"
            (is (= [[:codex (:default-model (vendors/route-entry vendors/seed-table :openai :substrate/oauth))]] @submitted)))
          (finally (addon-proto/shutdown! instance)))))))

(def ^:private env
  {:table   vendors/seed-table
   :catalog (catalog/catalog {:table vendors/seed-table
                              :subscriptions {:providers {:claude {}}}
                              :key-vendors [:groq]
                              :direct-oauth-providers #{:anthropic :chatgpt :kimi}})
   :default-request {:provider :anthropic}})

(defn- door [seen]
  (pwave/single-ling-backend
   (substrate/compose-wave-backend
    (recording-backend seen)
    (reify run/IRunSubmit (submit! [_ _] {:error :unexpected}))
    true)
   (pwave/substrate-opts env)))

(deftest every-host-spawn-carries-a-route
  (let [seen (atom [])
        b    (door seen)]
    (doseq [ctx [{:id "a" :provider :chatgpt :model "gpt-6-sol"}
                 {:id "b" :provider :anthropic :model "claude-opus-5-5"}
                 {:id "c"}
                 {:id "d" :provider :groq :model "other-model"}]]
      (is (= (:id ctx) (headless/headless-spawn! b ctx {:task "ping"}))))
    (is (every? (comp some? :provider/ref first) @seen))
    (is (= [:substrate/oauth-direct :substrate/oauth-direct :substrate/oauth-direct :substrate/key]
           (mapv (comp :provider/substrate :provider/ref first) @seen)))
    (is (= (:default-model (vendors/route-entry vendors/seed-table :anthropic :substrate/oauth-direct))
           (:model (first (nth @seen 2))))
        "a ctx naming nothing runs as the host default request, on OAuth")))

(deftest the-host-door-refuses-before-anything-spawns
  (let [seen (atom [])
        b    (door seen)]
    (testing "a pinned unreachable substrate"
      (let [e (refusal #(headless/headless-spawn! b {:id "bad" :provider [:groq :oauth]} {:task "ping"}))]
        (is (= :ling/unroutable (:error (ex-data e))))
        (is (= :route/substrate-unavailable (:cause (ex-data e))))
        (is (re-find #":route/substrate-unavailable" (ex-message e)) "hive-mcp prints only the message")))
    (testing "a model naming no vendor"
      (is (= :route/unknown-vendor
             (:cause (ex-data (refusal #(headless/headless-spawn! b {:id "x" :model "mystery"} {:task "t"})))))))
    (testing "auth=api-key on a host that reaches no Anthropic key route"
      (is (= :route/substrate-unavailable
             (:cause (ex-data (refusal #(headless/headless-spawn! b {:id "k" :model "claude"}
                                                                  {:task "t" :auth "api-key"})))))))
    (is (empty? @seen))))
