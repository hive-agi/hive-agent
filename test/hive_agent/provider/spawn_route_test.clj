;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.spawn-route-test
  "The spawn-route port over hive-agent's resolver: every spelling of the
   design gap table (report section 2), the port's own
   conformance suite, preflight and param-docs.

   The router is driven through hive-spi.agent.spawn-route (the port) and its
   conformance suite; nothing here re-implements the resolver's check order,
   and no test uses with-redefs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.provider :as provider]
            [hive-agent.llm.provider.model :as model]
            [hive-agent.llm.provider.policy :as policy]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.spawn-route :as spawn-route]
            [hive-agent.provider.vendors :as vendors]
            [hive-dsl.result :as r]
            [hive-spi.agent.spawn-route :as sr]
            [hive-spi.agent.spawn-route.registry :as registry]
            [hive-agent.provider.host :as host]
            [hive-agent.llm.gemini :as gemini]
            [hive-agent.auth.gemini :as gemini-auth]
            [clojure.java.io :as io]))

(def t vendors/seed-table)

(def catalog
  "The host reaches google on every substrate: the agy mount (:substrate/oauth),
   the direct Code Assist rail (:substrate/oauth-direct) and its own key
   (:substrate/key). The same for the other table vendors."
  (cat/catalog {:table t
                :subscriptions {:providers {:claude {} :codex {} :kimi {} :agy {}}}
                :key-vendors [:anthropic :openai :moonshot :gemini-openai-shim
                              :openrouter :venice :groq]
                :direct-oauth-providers #{:anthropic :chatgpt :kimi :gemini}}))

(def key-only-catalog
  "A host with no subscription mount and no direct rail: google is reachable
   only on its key route."
  (cat/catalog {:table t
                :subscriptions {:providers {}}
                :key-vendors [:gemini-openai-shim]
                :direct-oauth-providers #{}}))

(defn env
  "The routing env; KEY? decides whether the key-of port finds a key. CAT* is
   the catalog (the full host by default)."
  ([key?] (env key? catalog))
  ([key? cat*]
   {:table           t
    :catalog         cat*
    :key-of          (fn [entry] (when key? (str "key-for-" (:env entry))))
    :fallbacks       (constantly nil)
    :default-model   (constantly nil)
    :default-request {:provider :anthropic}}))

(defn router
  "A SpawnRouter over the routing env."
  ([key?] (router key? catalog))
  ([key? cat*] (spawn-route/make-router (env key? cat*))))

;;; ------------------------------------------------------------ gap table

(def gemini-spellings
  "Every spelling of the design gap table that must reach the Gemini
   subscription, and the substrate it lands on (agy, google's first OAuth
   route)."
  [{:model "gemini-4-hydrogen"}
   {:model "gemini:gemini-4-hydrogen"}
   {:provider "gemini" :model "gemini-4-hydrogen"}
   {:model "gemini"}
   {:provider "google" :model "gemini"}
   {:model "google/gemini-4-hydrogen"}
   {:model "gemini/gemini-4-hydrogen"}
   {:model "google:gemini-4-hydrogen"}
   {:model "agy:gemini-4-hydrogen"}
   {:provider "google:oauth" :model "gemini-4-hydrogen"}])

(deftest every-gemini-spelling-reaches-the-subscription
  (let [rt (router false)
        default-model (:default-model (vendors/route-entry t :google :substrate/oauth))]
    (doseq [{:keys [model] :as request} gemini-spellings]
      (let [res (sr/route-spawn rt request)
            expected (if (= "gemini" model) default-model "gemini-4-hydrogen")]
        (is (r/ok? res) (pr-str request))
        (is (= {:provider "google" :model expected :substrate :substrate/oauth
                :requested-model? true :available-models? [default-model]}
               (select-keys (:ok res)
                            [:provider :model :substrate :requested-model? :available-models?]))
            (pr-str request))))))

(deftest the-bare-alias-takes-the-routes-default-model
  (doseq [request [{:model "gemini"}
                   {:provider "google" :model "gemini"}
                   {:provider "gemini"}]]
    (let [res (sr/route-spawn (router false) request)]
      (is (r/ok? res) (pr-str request))
      (is (= "google" (:provider (:ok res))) (pr-str request))
      (is (= (:default-model (vendors/route-entry t :google :substrate/oauth))
             (:model (:ok res))) (pr-str request))
      (is (= (contains? request :model) (:requested-model? (:ok res))) (pr-str request)))))

(deftest a-substrate-pin-selects-the-substrate
  (testing "provider google:oauth pins the agy subscription route"
    (let [res (sr/route-spawn (router false)
                              {:provider "google:oauth" :model "gemini-4-hydrogen"})]
      (is (r/ok? res))
      (is (= "google" (:provider (:ok res))))
      (is (= :substrate/oauth (:substrate (:ok res))))))
  (testing "provider google:key pins the vendor's own key route"
    (let [res (sr/route-spawn (router true)
                              {:provider "google:key" :model "gemini-4-hydrogen"})]
      (is (r/ok? res))
      (is (= "google" (:provider (:ok res))))
      (is (= :substrate/key (:substrate (:ok res)))))))

(deftest a-claude-model-with-provider-gemini-is-refused
  ;; Review: a claude model cannot reach the Gemini
  ;; subscription by accident. Both name table vendors, so the resolver's
  ;; choose-vendor refuses the pair before any route is taken.
  (let [res (sr/route-spawn (router false)
                            {:provider "gemini" :model "claude-opus-5-5"})]
    (is (r/err? res))
    (is (= :route/model-vendor-mismatch (:error res)))
    (is (string? (:message res)))
    (is (string? (:fix res)))))

(deftest an-unknown-provider-is-refused-with-a-result
  (let [res (sr/route-spawn (router false) {:provider "no-such-vendor" :model "whatever"})]
    (is (r/err? res))
    (is (keyword? (:error res)))
    (is (string? (:message res)))
    (is (string? (:fix res)))))

(deftest a-keyed-vendor-with-a-gemini-model-routes-per-the-vendor-table
  ;; The design report's row: venice is not a table vendor, so the resolver
  ;; routes venice:gemini-… to the key-only vendor :venice on its key, and the
  ;; model keeps its prefix. hive-agent's LLM-layer model refusal then refuses
  ;; the subscription family at call time (asserted below), so nothing is
  ;; billed a family the vendor does not serve. The router does not duplicate
  ;; that refusal: the design report adds it only if the LLM layer does not
  ;; already block it, and it does.
  (let [res (sr/route-spawn (router true) {:model "venice:gemini-4-hydrogen"})]
    (is (r/ok? res))
    (is (= "venice" (:provider (:ok res))))
    (is (= :substrate/key (:substrate (:ok res))))
    (is (= "venice:gemini-4-hydrogen" (:model (:ok res))))))

(deftest the-llm-layer-refuses-a-subscription-family-on-a-keyed-vendor
  ;; Confirms the design report's condition (section 2): the LLM-layer guard
  ;; already blocks a subscription family on a keyed vendor, so the router
  ;; routes and the guard refuses.
  (let [guard (assoc provider/subscription-guard :auth-mode nil)]
    (is (some? (policy/model-refusal :venice (get model/seed-registry :venice)
                                     "gemini-4-hydrogen" guard)))
    (is (some? (policy/model-refusal :openrouter (get model/seed-registry :openrouter)
                                     "gemini-3-8-flash" guard)))
    (is (nil? (policy/model-refusal :gemini-openai-shim
                                    (get model/seed-registry :gemini-openai-shim)
                                    "gemini-2.5-pro" (assoc guard :auth-mode :api-key))))))

;;; ------------------------------------------------------------ conformance

(deftest the-port-conformance-suite-passes
  (let [rt  (router true)
        out (sr/conformance rt {:ok-request         {:provider "gemini" :model "gemini-4-hydrogen"}
                                :refused-request    {:provider "gemini" :model "claude-opus-5-5"}
                                :preflight-provider "google"})]
    (is (seq out))
    (doseq [row out]
      (is (:ok? row) (str (:case row) " -> " (pr-str (:detail row)))))))

;;; -------------------------------------------------------------- preflight

(deftest preflight-refuses-a-throttled-subscription
  ;; Exhausted credit: a recent HTTP 429 on the vendor's subscription (the
  ;; rate-limit ledger) is a refusal the spawn path can act on.
  (try
    (ledger/record-429! :google 60000)
    (let [refusal (sr/preflight (router true) "google")]
      (is (= :spawn-route/rate-limited (:error refusal)))
      (is (string? (:message refusal)))
      (is (string? (:fix refusal))))
    (finally (ledger/clear!)))
  ;; Another vendor is unaffected.
  (is (nil? (sr/preflight (router true) "anthropic"))))

(deftest preflight-names-the-missing-key-of-a-key-only-vendor
  (let [refusal (sr/preflight (router false key-only-catalog) "google")]
    (is (= :spawn-route/missing-key (:error refusal)))
    (is (re-find #"GEMINI_API_KEY" (:fix refusal)))
    (is (re-find #"gemini-api-key" (:fix refusal))))
  (testing "a configured key lets the provider serve"
    (is (nil? (sr/preflight (router true key-only-catalog) "google"))))
  (testing "a provider the router does not know is not preflighted"
    (is (nil? (sr/preflight (router true) "no-such-vendor")))))

;;; -------------------------------------------------------------- param docs

(deftest param-docs-are-generated-from-the-vendor-table
  (let [docs (sr/param-docs (router true))]
    (is (sr/valid-param-docs? docs))
    (is (string? (:provider docs)))
    (is (string? (:model docs)))
    (testing "a new vendor needs no doc edit: the text names every table vendor"
      (doseq [v (keys t)]
        (is (re-find (re-pattern (name v)) (:provider docs)) (str "provider text: " (name v)))
        (is (re-find (re-pattern (:label (get t v))) (:model docs)) (str "model text: " (name v)))))
    (testing "the provider text names the substrate-pin spelling"
      (is (re-find #"vendor:substrate" (:provider docs))))))

;;; -------------------------------------------------------------------- slot

(deftest install-and-clear-the-slot
  (spawn-route/clear!)
  (is (not (registry/router-set?)))
  (try
    (spawn-route/install! (env true))
    (is (registry/router-set?))
    (testing "the host asks the slot and gets the router's route"
      (let [res (registry/route-spawn {:model "gemini-4-hydrogen"})]
        (is (r/ok? res))
        (is (= "google" (:provider (:ok res))))))
    (is (sr/valid-param-docs? (registry/param-docs)))
    (finally
      (spawn-route/clear!)))
  (testing "clearing the slot restores the Noop passthrough"
    (is (not (registry/router-set?)))
    (is (registry/noop? (registry/get-router)))))

(comment
  (require '[clojure.test :refer [run-tests]])
  (run-tests 'hive-agent.provider.spawn-route-test))

;;; ------------------------------------------- an earlier bug report

(def no-agy-catalog
  "A host that mounts codex but not agy; the direct Code Assist rail is up,
   so a silent reroute of an agy request would have somewhere to go."
  (cat/catalog {:table t
                :subscriptions {:providers {:codex {}}}
                :key-vendors [:venice]
                :direct-oauth-providers #{:gemini}}))

(deftest an-agy-model-is-refused-when-agy-is-not-mounted
  ;; AGY-EDGES item 1: agy:<m> went silently to
  ;; :substrate/oauth-direct. It is refused, naming the missing subscription.
  (doseq [request [{:model "agy:gemini-4-hydrogen"} {:provider "agy"}
                   {:provider "agy" :model "gemini-4-hydrogen"}]]
    (let [res (sr/route-spawn (router false no-agy-catalog) request)]
      (is (r/err? res) (pr-str request))
      (is (= :route/subscription-not-mounted (:error res)) (pr-str request))
      (is (re-find #"agy" (:message res)) (pr-str request))
      (is (re-find #"agy" (:fix res)) (pr-str request))))
  (testing "mounted, agy:<m> runs on the agy route with the bare model"
    (let [res (sr/route-spawn (router false) {:model "agy:gemini-4-hydrogen"})]
      (is (= ["google" "gemini-4-hydrogen" :substrate/oauth]
             ((juxt :provider :model :substrate) (:ok res))))))
  (testing "a plain gemini model still takes any reachable route"
    (is (r/ok? (sr/route-spawn (router false no-agy-catalog) {:model "gemini-4-hydrogen"})))))

(defn- key-only-env
  "The routing env with a key-only registry port: venice bills
   VENICE_API_KEY / :venice-api-key, ollama-compat is keyless."
  [key?]
  (assoc (env key?)
         :key-only-entry {:venice {:env "VENICE_API_KEY" :secret :venice-api-key}}))

(deftest preflight-refuses-a-key-only-vendor-with-no-key
  ;; Feedback 2026-12-15 item 2: the cheap tier routed to venice, which had no
  ;; key, and the run failed after it started.
  (let [refusal (sr/preflight (spawn-route/make-router (key-only-env false)) "venice")]
    (is (= :spawn-route/missing-key (:error refusal)))
    (is (= "provider venice has no key (secret :venice-api-key); set it or pick another model"
           (:message refusal)))
    (is (re-find #"VENICE_API_KEY" (:fix refusal))))
  (testing "with a key it serves"
    (is (nil? (sr/preflight (spawn-route/make-router (key-only-env true)) "venice"))))
  (testing "a keyless or unknown key-only vendor is not refused"
    (is (nil? (sr/preflight (spawn-route/make-router (key-only-env false)) "ollama-compat")))))

;;; --------------------------- a direct OAuth rail with no login and no key

(def direct-only-catalog
  "A host with no agy mount: google is reachable on the direct Code Assist
   rail and on its key route, nothing else."
  (cat/catalog {:table t
                :subscriptions {:providers {}}
                :key-vendors [:gemini-openai-shim]
                :direct-oauth-providers #{:gemini}}))

(defn- direct-env
  "The routing env over CAT*: the :direct-credential? port answers LOGIN? for
   every direct route, and :key-of finds a key when KEY?."
  [cat* login? key?]
  (assoc (env key? cat*) :direct-credential? (constantly login?)))

(defn- preflight-of
  [cat* login? key? provider]
  (sr/preflight (spawn-route/make-router (direct-env cat* login? key?)) provider))

(deftest preflight-refuses-a-direct-rail-with-no-login-and-no-key
  (doseq [provider ["google" "gemini"]]
    (let [refusal (preflight-of direct-only-catalog false false provider)]
      (is (sr/valid-refusal? refusal) provider)
      (is (= :spawn-route/missing-credential (:error refusal)) provider)
      (is (= "provider google has no gemini login and no key; sign in or set a key, or pick another model"
             (:message refusal)))
      (is (= "sign in with the gemini CLI, or set GEMINI_API_KEY or the hive secret gemini-api-key, or pick another model"
             (:fix refusal)))))
  (testing "a login, or a key on the key route, lets it serve"
    (is (nil? (preflight-of direct-only-catalog true false "google")))
    (is (nil? (preflight-of direct-only-catalog false true "google"))))
  (testing "a mounted CLI runtime (agy) owns its own login and is not judged"
    (is (nil? (preflight-of catalog false false "google"))))
  (testing "a port that cannot tell, or no port at all, refuses nothing"
    (is (nil? (preflight-of direct-only-catalog nil false "google")))
    (is (nil? (sr/preflight (router false direct-only-catalog) "google"))))
  (testing "another vendor's direct rail is not judged by google's answer"
    (is (nil? (preflight-of direct-only-catalog false false "anthropic")))))

(defn- with-gemini
  "Run F with ENV as the only environment, no stored secret, and the Gemini
   CLI login file at FILE."
  [env file f]
  (binding [gemini/*env*          (fn [k] (get env k))
            gemini/*stored-secret* (constantly nil)
            gemini-auth/location  (fn [] {:file file :endpoint gemini-auth/default-endpoint})]
    (f)))

(deftest the-host-port-reads-the-gemini-login-then-its-key
  (let [none (io/file "/nonexistent/oauth_creds.json")
        login (doto (java.io.File/createTempFile "oauth_creds" ".json") (.deleteOnExit))]
    (spit login "{\"access_token\":\"t\",\"refresh_token\":\"r\",\"expiry_date\":0}")
    (is (false? (with-gemini {} none #(host/direct-credential? {:source :gemini}))))
    (is (true? (with-gemini {"GOOGLE_API_KEY" "k"} none #(host/direct-credential? {:source :gemini}))))
    (is (true? (with-gemini {} login #(host/direct-credential? {:source :gemini}))))
    (testing "a source with no method is not judged"
      (is (nil? (host/direct-credential? {:source :chatgpt}))))))
