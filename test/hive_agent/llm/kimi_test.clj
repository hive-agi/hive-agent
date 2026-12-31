;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.llm.kimi-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [hive-agent.auth.kimi :as auth]
            [hive-agent.llm.kimi :as kimi]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.router :as router]
            [hive-agent.llm.openrouter :as compat]
            [hive-agent.llm.provider.model :as model]
            [hive-agent.runtime.kimi :as runtime]
            [hive-agent.llm.kimi.identity :as identity]))

(deftest expiry-and-refresh-shape
  (is (not (auth/needs-refresh? {:access_token "a" :expires_at 1100} 1000)))
  (is (auth/needs-refresh? {:access_token "a" :expires_at 1050} 1000))
  (is (auth/needs-refresh? {:access_token "a"} 1000))
  (is (= {:client_id auth/client-id :grant_type "refresh_token" :refresh_token "r"}
         (auth/refresh-request "r")))
  (let [out (auth/merge-refreshed {:access_token "old" :refresh_token "r" :other "keep"}
                                   {:access_token "new" :refresh_token "rotated" :expires_in 3600}
                                   1000)]
    (is (= 4600 (:expires_at out)))
    (is (= "rotated" (:refresh_token out)))
    (is (= "keep" (:other out))))
  (is (= :kimi/invalid-refresh
         (:error (ex-data (try (auth/merge-refreshed {} {:access_token "a"} 0)
                               (catch Exception e e)))))))

(deftest routes-only-explicit-kimi-models
  (is (= :kimi (router/resolve-provider-key {:model "kimi:kimi-for-coding"})))
  (is (= :kimi (router/resolve-provider-key {:provider :kimi :model "kimi-for-coding"})))
  (is (= :openai-compat (router/resolve-provider-key {:model "kimi-for-coding"})))
  (is (= "kimi-for-coding" (kimi/model-id "kimi:kimi-for-coding")))
  (is (contains? (router/known-provider-keys) :kimi))
  (is (instance? hive_agent.llm.kimi.KimiProvider (:kimi (:providers (router/->llm-router)))))
  (is (= "https://api.kimi.ai/coding/v1/chat/completions"
         (get-in model/seed-registry [:kimi :api-url]))))

(deftest credential-path-honours-cli-slot-and-region
  (let [loc (with-redefs-fn {#'hive-agent.auth.kimi/subscription
                               (fn [] {:region :global :credentials "/nonexistent/kimi-credentials"})}
              auth/location)]
    (is (= (str "kimi-code-env-" (last (str/split (runtime/oauth-key :global) #"-")) ".json")
           (.getName (:file loc))))
    (is (= "https://auth.kimi.ai" (:oauth-host loc)))))

(deftest a-401-re-reads-credentials-and-retries-once
  (let [seen (atom []) refreshes (atom 0)
        location {:file :test :region :global :oauth-host "https://auth.kimi.ai"
                  :base-url "https://api.kimi.ai/coding/v1"}
        call (fn [params]
               (swap! seen (fn [xs] (conj xs (select-keys params [:model :provider :api-key :kimi/api-url]))))
               (if (= 1 (count @seen))
                 (throw (ex-info "unauthorized" {:status 401}))
                 {:content "PONG"}))]
    (with-redefs [auth/location (fn [] location)
                  auth/access! (fn [_ force?]
                                 (when force? (swap! refreshes inc))
                                 {:token (if force? "t2" "t1") :base-url (:base-url location)})
                  compat/chat-completion call]
      (is (= "PONG" (:content (proto/chat-completion (kimi/make-provider)
                                                        {:model "kimi:kimi-for-coding" :messages []})))))
    (is (= ["t1" "t2"] (map :api-key @seen)))
    (is (= ["kimi-for-coding" "kimi-for-coding"] (map :model @seen)))
    (is (= :kimi (:provider (first @seen))))
    (is (= 1 @refreshes))))

(deftest second-401-is-not-retried
  (let [calls (atom 0) refreshes (atom 0)]
    (with-redefs [auth/location (fn [] {:base-url "https://api.kimi.ai/coding/v1"})
                  auth/access! (fn [_ forced?] (when forced? (swap! refreshes inc))
                                 {:token "t" :base-url "https://api.kimi.ai/coding/v1"})
                  compat/chat-completion-stream (fn [_] (swap! calls inc)
                                                  (throw (ex-info "unauthorized" {:status 401})))]
      (is (thrown? clojure.lang.ExceptionInfo
                   (proto/chat-completion-stream (kimi/make-provider) {:model "kimi:kimi-for-coding"}))))
    (is (= 2 @calls))
    (is (= 1 @refreshes))))

(deftest non-401-fails-without-refresh
  (let [calls (atom 0)]
    (with-redefs [auth/location (fn [] {})
                  auth/access! (fn [_ _] {:token "t" :base-url "https://api.kimi.ai/coding/v1"})
                  compat/chat-completion (fn [_] (swap! calls inc)
                                           (throw (ex-info "bad request" {:status 400})))]
      (is (thrown? clojure.lang.ExceptionInfo
                   (proto/chat-completion (kimi/make-provider) {:model "kimi:kimi-for-coding"}))))
    (is (= 1 @calls))))

;; ---------------------------------------------------------------------------
;; Client identity. Stubs behind the ports;
;; no with-redefs.
;; ---------------------------------------------------------------------------

(def ^:private facts
  {:version "2.1.1" :device-id "dev-123" :hostname "hôst-1"
   :os-name "Linux" :os-version "6.8.0" :os-arch "amd64"})

(def ^:private msh-headers
  #{"X-Msh-Platform" "X-Msh-Version" "X-Msh-Device-Name" "X-Msh-Device-Model"
    "X-Msh-Os-Version" "X-Msh-Device-Id"})

(deftest client-headers-are-the-cli-identity-pure-and-ascii
  (let [h (identity/client-headers facts)]
    (is (= h (identity/client-headers facts)) "deterministic")
    (is (= {"User-Agent" "kimi-code-cli/2.1.1"
            "X-Msh-Platform" "kimi_code_cli"
            "X-Msh-Version" "2.1.1"
            "X-Msh-Device-Name" "hst-1"
            "X-Msh-Device-Model" "Linux 6.8.0 x64"
            "X-Msh-Os-Version" "6.8.0"
            "X-Msh-Device-Id" "dev-123"}
           h))
    (is (every? #(re-matches #"[\x20-\x7E]+" %) (vals h)))))

(deftest client-headers-drop-blank-facts-and-default-the-version
  (let [h (identity/client-headers {:hostname " " :device-id nil})]
    (is (= (str "kimi-code-cli/" identity/default-version) (get h "User-Agent")))
    (is (= identity/default-version (get h "X-Msh-Version")))
    (is (= "kimi_code_cli" (get h "X-Msh-Platform")))
    (is (not-any? #(contains? h %) ["X-Msh-Device-Name" "X-Msh-Device-Id"
                                    "X-Msh-Device-Model" "X-Msh-Os-Version"])))
  (is (= "macOS 14.5 arm64"
         (identity/device-model {:os-name "Mac OS X" :os-version "14.5" :os-arch "aarch64"}))))

(defn- stub-provider [sent seen-locations]
  (let [location {:base-url "https://api.kimi.ai/coding/v1" :home "/k" :client-version "2.1.1"}
        send (fn [params] (swap! sent conj params) {:content "PONG"})]
    (kimi/make-provider {:host-facts (fn [location] (swap! seen-locations conj location) facts)
                         :location (fn [] location)
                         :access (fn [_ _] {:token "t" :base-url (:base-url location)})
                         :complete send
                         :stream send})))

(deftest a-kimi-request-carries-user-agent-and-six-msh-headers
  (doseq [call [proto/chat-completion proto/chat-completion-stream]]
    (let [sent (atom []) seen (atom [])
          provider (stub-provider sent seen)]
      (is (= "PONG" (:content (call provider {:model "kimi:kimi-for-coding" :messages []
                                              :extra-headers {"X-Caller" "kept"}}))))
      (let [h (:extra-headers (first @sent))]
        (is (= "kimi-code-cli/2.1.1" (get h "User-Agent")))
        (is (= msh-headers (set (filter #(str/starts-with? % "X-Msh-") (keys h)))))
        (is (= "kept" (get h "X-Caller")) "the caller's own headers survive"))
      (is (= "/k" (:home (first @seen))) "facts are read for the resolved location"))))

(deftest request-params-merges-client-headers-over-caller-headers
  (is (= {"A" "caller" "User-Agent" "kimi-code-cli/9"}
         (:extra-headers (kimi/request-params {:extra-headers {"A" "caller" "User-Agent" "x"}}
                                              {:token "t" :base-url "u"}
                                              {"User-Agent" "kimi-code-cli/9"})))))
