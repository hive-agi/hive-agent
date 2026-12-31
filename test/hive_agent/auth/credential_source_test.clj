(ns hive-agent.auth.credential-source-test
  "Facets for hive-agent.auth.credential-source: the pure credential views
   and provider selection from their contracts, and a golden over the three
   sources with every effect injected (in-memory reads, counting refreshes).
   No credentials file is touched."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.auth.credential-source :as src]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private ClaudeCreds
  [:maybe [:map
           [:accessToken {:optional true} [:enum "access-fixture"]]
           [:expiresAt {:optional true} [:int {:min 0 :max 10}]]
           [:accountUuid {:optional true} [:enum "acct-fixture"]]
           [:emailAddress {:optional true} [:enum "user@example.invalid"]]]])

(deftrifecta-from-schema anthropic-credential
  hive-agent.auth.credential-source/anthropic-credential
  {:in  [:cat ClaudeCreds]
   :out src/RailCredential
   :rel (fn [[c] out]
          (if (:accessToken c)
            (= out {:token (:accessToken c) :expires-at (:expiresAt c)
                    :account (or (:accountUuid c) (:emailAddress c))})
            (nil? out)))})

(def ^:private KimiCreds
  [:maybe [:map
           [:access_token {:optional true} [:enum "access-fixture"]]
           [:expires_at {:optional true} [:or [:int {:min 0 :max 10}] [:enum "soon"]]]]])

(deftrifecta-from-schema kimi-credential
  hive-agent.auth.credential-source/kimi-credential
  {:in  [:cat KimiCreds]
   :out [:maybe [:map [:token :any] [:expires-at [:maybe :int]] [:account :nil]]]
   ;; seconds become ms; a non-numeric expiry is dropped, never thrown on
   :rel (fn [[c] out]
          (if (:access_token c)
            (= (:expires-at out) (when (number? (:expires_at c)) (* 1000 (:expires_at c))))
            (nil? out)))})

(def ^:private Params
  [:map
   [:provider {:optional true} [:enum :anthropic "anthropic" :chatgpt :codex :kimi :gemini :google :openrouter]]
   [:model {:optional true} [:enum "claude-opus-fixture" "anthropic/x" "codex:gpt" "chatgpt/x"
                             "kimi:k2" "gemini:gemini-2.5-pro" "google/gemini-2.5-pro" "gpt-4o"]]
   [:api-key {:optional true} [:enum "" "key-fixture"]]])

(defn- by-provider [p]
  (case (some-> p keyword)
    :anthropic :anthropic
    (:chatgpt :codex) :chatgpt
    :kimi :kimi
    (:gemini :google) :gemini
    nil))

(defn- by-model [m]
  (cond (nil? m) nil
        (or (.startsWith ^String m "claude-") (.startsWith ^String m "anthropic/")) :anthropic
        (or (.startsWith ^String m "chatgpt") (.startsWith ^String m "codex")) :chatgpt
        (.startsWith ^String m "kimi") :kimi
        (or (.startsWith ^String m "gemini") (.startsWith ^String m "google/")) :gemini))

(deftrifecta-from-schema oauth-provider-key
  hive-agent.auth.credential-source/oauth-provider-key
  {:in              [:cat Params]
   :out             [:maybe [:enum :anthropic :chatgpt :kimi :gemini]]
   :rel             (fn [[{:keys [provider model api-key]}] out]
                      (let [k (if provider (by-provider provider) (by-model model))]
                        (= out (when-not (and (= :anthropic k) (seq api-key)) k))))
   :classify        (fn [_ out] out)
   :classify-domain #{nil :anthropic :chatgpt :kimi :gemini}
   :classify-floor  5
   :num-tests       300})

(defn- sources-trace
  "current and reload! of each source over in-memory effects."
  []
  (let [rereads   (atom 0)
        refreshes (atom 0)
        anthropic (src/anthropic-source "fixture-profile"
                                        {:read-fn   (fn [_] {:accessToken "access-a" :expiresAt 5
                                                             :accountUuid "acct-a"})
                                         :reread-fn (fn [_] (swap! rereads inc))})
        chatgpt   (src/chatgpt-source {:read-fn    (fn [] {:tokens {:access_token "not-a-jwt"
                                                                    :account_id "acct-c"}})
                                       :refresh-fn (fn [] (swap! refreshes inc)
                                                     {:tokens {:access_token "refreshed-c"}})
                                       :now-fn     (constantly 0)})
        kimi      (src/kimi-source {:read-fn    (fn [] {:access_token "access-k" :expires_at 100})
                                    :refresh-fn (fn [_] (throw (ex-info "refresh down" {:error :fixture})))
                                    :now-fn     (constantly 1000)})
        gemini    (src/gemini-source {:read-fn    (fn [] {:access_token "access-g" :expiry_date 5000
                                                          :email "user@example.invalid"})
                                      :refresh-fn (fn [] (swap! refreshes inc)
                                                    {:access_token "refreshed-g" :expiry_date 99000
                                                     :email "user@example.invalid"})
                                      :now-fn     (constantly 1000)})]
    {:anthropic {:current (src/current anthropic) :reload (src/reload! anthropic)}
     :chatgpt   {:current (src/current chatgpt) :reload (src/reload! chatgpt)}
     ;; a failing refresh is swallowed to nil, never thrown
     :kimi      {:current (src/current kimi) :reload (src/reload! kimi)}
     :gemini    {:current (src/current gemini) :reload (src/reload! gemini)}
     :rereads   @rereads
     :refreshes @refreshes}))

(deftest-golden sources-over-injected-effects
  "test/golden/auth/credential-sources.edn"
  (sources-trace))

(deftest an-api-key-provider-has-no-source
  (is (nil? (src/source-for {:provider :openrouter :model "gpt-4o"}))))
