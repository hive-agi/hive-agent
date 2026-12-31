(ns hive-agent.provider.headless-provides-test
  "The :hive-agent headless backend registers the providers it serves
   (:provides), derived at registration from the router's known provider
   keys and the door's addressable set, so the host's spawn-mode gate
   refuses a provider no route serves."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.router :as router]
            [hive-agent.provider.catalog :as catalog]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.wave :as pwave]
            [hive-mcp.agent.ling.headless-registry :as registry]
            [hive-spi.addon.headless :as headless]))

(def ^:private opts
  (pwave/substrate-opts
   {:table   vendors/seed-table
    :catalog (catalog/catalog {:table vendors/seed-table
                               :subscriptions {:providers {:claude {}}}
                               :key-vendors [:groq]
                               :direct-oauth-providers #{:anthropic :chatgpt :kimi}})}))

(def ^:private stub-backend
  (reify headless/IHeadlessBackend
    (headless-id [_] ::stub)
    (headless-spawn! [_ ctx _] (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ _] nil)
    (headless-interrupt! [_ _] nil)))

(deftest provides-is-derived-from-the-router-keys
  (let [provides (:provides (pwave/headless-registration opts))]
    (is (set? provides))
    (is (every? provides (router/known-provider-keys))
        "every provider the router knows is served")
    (is (every? provides (filter keyword? (:known-providers opts)))
        "every spelling the door can route is served")
    (is (= (into (set (router/known-provider-keys))
                 (keys (vendors/oauth-aliases vendors/seed-table)))
           (:provides (pwave/headless-registration nil)))
        "with no door opts, the router's keys plus every vendor-table spelling")
    (is (= 10 (:priority (pwave/headless-registration opts))))
    (is (contains? (:capabilities (pwave/headless-registration opts)) :chat-points))))

(deftest the-host-registry-refuses-a-provider-no-route-serves
  ;; The host gates (make-spawn-params' provider check and
  ;; best-headless-for-provider) both read :provides from this metadata;
  ;; the spawn namespace itself cannot load in this test JVM (netty clash),
  ;; so the registry's own selection is the observable refusal.
  (let [mode ::provides-probe]
    (try
      (registry/register-headless! mode stub-backend
                                   (assoc (pwave/headless-registration opts) :priority 1000000))
      (testing "the registered metadata carries :provides"
        (is (= (:provides (pwave/headless-registration opts))
               (:provides (registry/headless-metadata mode)))))
      (testing "a known provider selects the backend"
        (is (= mode (registry/best-headless-for-provider :anthropic))))
      (testing "an unknown provider is refused"
        (is (not (contains? (:provides (registry/headless-metadata mode)) :no-such-vendor)))
        (is (nil? (registry/best-headless-for-provider :no-such-vendor))))
      (finally (registry/deregister-headless! mode)))))

