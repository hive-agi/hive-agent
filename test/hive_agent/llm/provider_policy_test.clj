(ns hive-agent.llm.provider-policy-test
  "The promote stratum, tested as what it is: pure functions over data.

   Not one `with-redefs` appears in this namespace. Every decision the provider
   subsystem makes is reachable by passing a registry and a config value as
   arguments, which is the whole point of splitting policy from collect."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.provider.model :as model]
            [hive-agent.llm.provider.policy :as policy]))

(def ^:private seed
  {:alpha {:api-url       "https://alpha.test/v1/chat/completions"
           :api-key-env   "ALPHA_API_KEY"
           :default-model "alpha-1"}
   :beta  {:api-url       "https://beta.test/v1/chat/completions"
           :api-key-env   "BETA_API_KEY"
           :default-model "beta-1"}
   :local {:api-url       "http://localhost:11434/v1/chat/completions"
           :api-key-env   nil
           :default-model "local-1"}
   :tmpl  {:api-url       "https://{resource}.test/deployments/{deployment}/chat"
           :api-key-env   "TMPL_API_KEY"
           :default-model "tmpl-1"
           :url-template  {:path-extra "?api-version=2024-10-21"
                           :vars       #{:resource :deployment}}}})

;; =============================================================================
;; Secret vocabulary
;; =============================================================================

(deftest secret-vocabulary-test
  (testing "the two spellings of a credential name round-trip"
    (is (= "AXON_API_KEY" (policy/secret-key->env-var :axon-api-key)))
    (is (= :axon-api-key (policy/env-var->secret-key "AXON_API_KEY")))
    (is (nil? (policy/secret-key->env-var nil)))
    (is (nil? (policy/env-var->secret-key nil))))

  (testing "a host-config entry names :secret-key; this registry names an env var"
    (is (= "AXON_API_KEY"
           (:api-key-env (policy/config-entry->registry-entry {:secret-key :axon-api-key}))))
    (is (nil? (:api-key-env (policy/config-entry->registry-entry {:secret-key nil})))
        "a declared nil secret means the provider needs no key")
    (is (= {:api-key-env "KEEP"}
           (policy/config-entry->registry-entry {:api-key-env "KEEP"}))
        "an entry that already names an env var is left alone")
    (is (= {:default-model "x"}
           (policy/config-entry->registry-entry {:default-model "x"}))
        "an entry that says nothing about its secret leaves the seed's alone")))

;; =============================================================================
;; overlay
;; =============================================================================

(deftest overlay-test
  (testing "a map merges field by field, config winning"
    (is (= "alpha-2" (get-in (policy/overlay seed {:alpha {:default-model "alpha-2"}})
                             [:alpha :default-model])))
    (is (= "https://alpha.test/v1/chat/completions"
           (get-in (policy/overlay seed {:alpha {:default-model "alpha-2"}})
                   [:alpha :api-url]))
        "untouched fields survive"))

  (testing "an unknown key adds a provider, with its env var derived"
    (let [reg (policy/overlay seed {:gamma {:api-url    "https://gamma.test/v1/chat/completions"
                                            :secret-key :gamma-api-key}})]
      (is (contains? reg :gamma))
      (is (= "GAMMA_API_KEY" (get-in reg [:gamma :api-key-env])))))

  (testing "false and nil remove"
    (is (not (contains? (policy/overlay seed {:alpha false}) :alpha)))
    (is (not (contains? (policy/overlay seed {:alpha nil}) :alpha))))

  (testing "anything else is ignored, and a missing config leaves the seed alone"
    (is (= seed (policy/overlay seed {:alpha "nonsense"})))
    (is (= seed (policy/overlay seed nil)))
    (is (= seed (policy/overlay seed {"alpha" {:default-model "x"}}))
        "a string key is not a provider keyword")))

(deftest host-registry-overlay-test
  (testing "a dispatch-routed host entry is not admitted: it names its own client"
    (let [host {:anthropic {:dispatch      :anthropic-oauth
                            :secret-key    :anthropic-api-key
                            :default-model "claude-sonnet-4-6"}}
          reg  (policy/overlay seed host)]
      (is (= seed reg))
      (is (not (contains? reg :anthropic))
          "admitting it hands a nil :api-url to the HTTP boundary at request time")))

  (testing "nor may a dispatch-routed entry overwrite a seeded wire entry"
    (is (= (:alpha seed)
           (:alpha (policy/overlay seed {:alpha {:dispatch      :anthropic-oauth
                                                 :default-model "hijacked"}})))))

  (testing "an entry naming no endpoint fails at resolution, not at request time"
    (let [reg (assoc seed :urlless {:api-key-env "URLLESS_API_KEY" :default-model "x"})
          e   (try (policy/resolve-provider reg {:provider :urlless})
                   (catch clojure.lang.ExceptionInfo ex ex))]
      (is (= :provider/no-endpoint (:type (ex-data e))))
      (is (= :urlless (:provider (ex-data e))))))

  (testing "an ordinary host entry still outranks the seed, field by field"
    (is (= "host-model"
           (get-in (policy/overlay seed {:alpha {:default-model "host-model"}})
                   [:alpha :default-model]))))

  (testing "dispatch-routed? reads the marker and nothing else"
    (is (model/dispatch-routed? {:dispatch :anthropic-oauth}))
    (is (not (model/dispatch-routed? {:api-url "https://x.test/v1/chat/completions"})))
    (is (not (model/dispatch-routed? nil)))))

(deftest host-outranks-the-seeded-default-model-test
  (let [own    (get-in model/seed-registry [model/default-provider :default-model])
        hosted (policy/overlay model/seed-registry
                               {model/default-provider {:default-model "host-chosen"}})]

    (testing "standalone, a request naming no model gets this repo's seeded default"
      (is (string? own))
      (is (= own (:model (policy/resolve-provider model/seed-registry {})))))

    (testing "hosted, the host config's default-model outranks the seed"
      (is (= "host-chosen" (:model (policy/resolve-provider hosted {})))))

    (testing "so the resolved model depends on whether hive-agent is hosted"
      (is (not= own (:model (policy/resolve-provider hosted {})))
          "intended: the config lever reaches default-model, not only endpoints"))))

;; =============================================================================
;; Resolution
;; =============================================================================

(deftest resolve-provider-test
  (testing "an explicit provider wins and supplies its default model"
    (is (= {:provider :beta :model "beta-1"}
           (select-keys (policy/resolve-provider seed {:provider :beta}) [:provider :model]))))

  (testing "a '<provider>:<model>' prefix routes and strips"
    (is (= {:provider :alpha :model "some-model"}
           (select-keys (policy/resolve-provider seed {:model "alpha:some-model"})
                        [:provider :model])))
    (is (= "unknown:some-model"
           (:model (policy/resolve-provider (assoc seed model/default-provider (:alpha seed))
                                            {:model "unknown:some-model"})))
        "a prefix naming no provider is part of the model name"))

  (testing "with nothing to go on the default provider answers"
    (is (= model/default-provider
           (:provider (policy/resolve-provider
                       (assoc seed model/default-provider (:alpha seed)) {})))))

  (testing "a provider the registry does not know fails loudly"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown LLM provider"
                          (policy/resolve-provider seed {:provider :nope})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown LLM provider"
                          (policy/resolve-provider (policy/overlay seed {:alpha false})
                                                   {:provider :alpha}))
        "removing a provider from config makes it unroutable, not silently default")))

(deftest resolve-api-url-test
  (testing "a plain entry hands back its :api-url"
    (is (= "https://alpha.test/v1/chat/completions"
           (policy/resolve-api-url (:alpha seed) {}))))

  (testing "a templated entry interpolates its vars and appends :path-extra"
    (is (= "https://acme.test/deployments/gpt-4o/chat?api-version=2024-10-21"
           (policy/resolve-api-url (:tmpl seed) {:resource "acme" :deployment "gpt-4o"})))))

;; =============================================================================
;; Credentials
;; =============================================================================

(deftest credential-test
  (testing "secret-plan names exactly what a collector must look up"
    (is (= {:env-var "ALPHA_API_KEY" :secret-key :alpha-api-key}
           (policy/secret-plan (:alpha seed))))
    (is (= {:env-var nil :secret-key nil} (policy/secret-plan (:local seed)))
        "a keyless provider owes no lookup at all"))

  (testing "explicit beats the store, the store beats the environment"
    (is (= "x" (policy/choose-api-key (:alpha seed) {:explicit "x" :stored "y" :env "z"})))
    (is (= "y" (policy/choose-api-key (:alpha seed) {:stored "y" :env "z"})))
    (is (= "z" (policy/choose-api-key (:alpha seed) {:env "z"})))
    (is (= "z" (policy/choose-api-key (:alpha seed) {:explicit "  " :stored "" :env "z"}))
        "blank counts as missing throughout"))

  (testing "a keyless provider resolves to no key rather than throwing"
    (is (nil? (policy/choose-api-key (:local seed) {}))))

  (testing "an entry that names a key nothing supplies throws :missing-api-key"
    (let [e (try (policy/choose-api-key (:alpha seed) {}) (catch clojure.lang.ExceptionInfo ex ex))]
      (is (= :missing-api-key (:type (ex-data e))))
      (is (= "ALPHA_API_KEY" (:env-var (ex-data e))))
      (is (= :alpha-api-key (:secret-key (ex-data e)))))))

;; =============================================================================
;; Availability
;; =============================================================================

(deftest availability-test
  (testing "a keyless entry is always callable; the others need their env var"
    (is (= #{:beta :local} (set (policy/available seed #{"BETA_API_KEY"}))))
    (is (= #{:local} (set (policy/available seed #{}))))
    (is (= #{:alpha :beta :local :tmpl}
           (set (policy/available seed #{"ALPHA_API_KEY" "BETA_API_KEY" "TMPL_API_KEY"})))))

  (testing "env-vars-of names exactly what a collector must resolve"
    (is (= #{"ALPHA_API_KEY" "BETA_API_KEY" "TMPL_API_KEY"}
           (set (policy/env-vars-of seed)))
        "the keyless provider contributes no lookup")))

;; =============================================================================
;; Domain predicates
;; =============================================================================

(deftest model-predicates-test
  (testing "keyless? and templated-url? partition the seed's shapes"
    (is (model/keyless? (:local seed)))
    (is (not (model/keyless? (:alpha seed))))
    (is (model/templated-url? (:tmpl seed)))
    (is (not (model/templated-url? (:alpha seed)))))

  (testing "tool-incompatible? reads :all and a per-model collection alike"
    (is (model/tool-incompatible? {:tool-incompatible-models :all} "anything"))
    (is (model/tool-incompatible? {:tool-incompatible-models #{"a"}} "a"))
    (is (model/tool-incompatible? {:tool-incompatible-models ["a"]} "a")
        "a config-supplied vector reads like the seeded set")
    (is (not (model/tool-incompatible? {:tool-incompatible-models #{"a"}} "b")))
    (is (not (model/tool-incompatible? {} "a"))))

  (testing "the shipped seed is internally consistent"
    (is (contains? model/seed-registry model/default-provider)
        "the fallback provider must resolve to an entry")
    (is (every? :api-url (vals model/seed-registry)))))

(comment
  (require '[clojure.test :refer [run-tests]])
  (run-tests 'hive-agent.llm.provider-policy-test))
