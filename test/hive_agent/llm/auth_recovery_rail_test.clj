(ns hive-agent.llm.auth-recovery-rail-test
  "The auth-recovery rail of hive-agent.llm.resilience/run-railway
   (OAUTH-CACHE-STALE, 2026-10-08): on an OAuth provider's auth/quota 4xx,
   invalidate + reload the credential once per episode; retry at once only
   when the token or account changed; otherwise today's rails decide.

   Ports: the credential is an in-memory ICredentialSource, progress lines go
   to a recording :progress-fn, sleeps to a recording :sleep-fn. No var is
   redefined, no file is touched."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.credential-source :as csrc]
            [hive-agent.llm.auth-recovery :as ar]
            [hive-agent.llm.resilience :as resilience]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Stubs
;; =============================================================================

(defn- source
  "An ICredentialSource whose in-memory copy is `cached` and whose source of
   truth is `disk` (atoms of {:token :expires-at :account}). reload! copies
   disk into the cache, or runs `refresh` when the disk token is expired."
  [cached disk reloads & [{:keys [refresh]}]]
  (reify csrc/ICredentialSource
    (current [_] @cached)
    (reload! [_]
      (swap! reloads inc)
      (reset! cached (if (and refresh (:expired? @disk)) (refresh @disk) @disk)))))

(defn- cred [token account] {:token token :expires-at 1791447200991 :account account})

(defn- provider
  "attempt-fn of a provider that accepts only `valid` and answers every other
   token with `failure` (an Err detail). Records the token hash of each call."
  [cached valid failure seen]
  (fn [_ _]
    (let [tok (:token @cached)]
      (swap! seen conj (ar/token-hash tok))
      (if (= tok valid)
        (r/ok {:content "ok"})
        (r/err :llm/call-failed failure)))))

(defn- railway [src attempt-fn progress sleeps & [extra]]
  (resilience/run-railway nil {:messages [] :provider :anthropic}
                          (merge {:attempt-fn        attempt-fn
                                  :agent-id          "ling-r"
                                  :credential-source src
                                  :progress-fn       #(swap! progress conj %)
                                  :sleep-fn          #(swap! sleeps conj %)}
                                 extra)))

(def seven-day
  {:status 429 :claim "seven_day" :reset 1791800000
   :body "{\"type\":\"error\",\"error\":{\"type\":\"rate_limit_error\",\"message\":\"usage limit seven_day\"}}"})

(defn- no-token-in? [lines & tokens]
  (not-any? (fn [l] (some #(str/includes? (pr-str l) %) tokens)) lines))

;; =============================================================================
;; The card's five cases
;; =============================================================================

(deftest seven-day-429-reload-yields-a-new-token-and-one-retry-succeeds
  (let [cached (atom (cred "tok-OLD-acct-a" "acct-a"))
        disk   (atom (cred "tok-NEW-acct-b" "acct-b"))
        reloads (atom 0) seen (atom []) progress (atom []) sleeps (atom [])
        result (railway (source cached disk reloads)
                        (provider cached "tok-NEW-acct-b" seven-day seen)
                        progress sleeps)]
    (is (r/ok? result))
    (is (= 2 (count @seen)) "the failed call and exactly one retry")
    (is (= [(ar/token-hash "tok-OLD-acct-a") (ar/token-hash "tok-NEW-acct-b")] @seen))
    (is (= 1 @reloads))
    (is (empty? @sleeps) "the retry is at once, no backoff")
    (testing "one progress line, hashes only"
      (is (= 1 (count @progress)))
      (is (= :retry (:verdict (first @progress))))
      (is (:account-changed? (first @progress)))
      (is (re-find #"account changed" (:message (first @progress))))
      (is (no-token-in? @progress "tok-OLD-acct-a" "tok-NEW-acct-b")))))

(deftest a-429-whose-reload-yields-the-same-token-falls-through-without-an-extra-retry
  (testing "a short 429: today's backoff rail, no extra call"
    (let [c (cred "tok-SAME" "acct-a")
          cached (atom c) disk (atom c)
          reloads (atom 0) seen (atom []) progress (atom []) sleeps (atom [])
          result (railway (source cached disk reloads)
                          (provider cached "never" {:status 429 :message "rate limited"} seen)
                          progress sleeps {:max-retries 2})]
      (is (r/err? result))
      (is (= :rate-limited (:recovery/rail result)))
      (is (= 3 (count @seen)) "1 call + today's 2 backoff retries, nothing more")
      (is (= 2 (count @sleeps)) "today's backoff ran")
      (is (= 1 @reloads) "one reload for the whole 429 episode")
      (is (= [:fall-through] (mapv :verdict @progress)))))
  (testing "a seven_day claim: today's fail-fast, no extra call"
    (let [c (cred "tok-SAME" "acct-a")
          cached (atom c) disk (atom c)
          reloads (atom 0) seen (atom []) progress (atom []) sleeps (atom [])
          result (railway (source cached disk reloads)
                          (provider cached "never" seven-day seen)
                          progress sleeps)]
      (is (r/err? result))
      (is (= :rate-limited (:recovery/rail result)))
      (is (= 1 (count @seen)) "fails fast: no retry at all")
      (is (empty? @sleeps))
      (is (= 1 @reloads)))))

(deftest a-401-refreshes-an-expired-token-then-retries
  (let [cached   (atom (cred "tok-EXPIRED" "acct-a"))
        disk     (atom (assoc (cred "tok-EXPIRED" "acct-a") :expired? true))
        refreshes (atom 0)
        refresh  (fn [_] (swap! refreshes inc) (cred "tok-REFRESHED" "acct-a"))
        reloads (atom 0) seen (atom []) progress (atom []) sleeps (atom [])
        result (railway (source cached disk reloads {:refresh refresh})
                        (provider cached "tok-REFRESHED"
                                  {:status 401 :message "authentication_error: OAuth token has expired"}
                                  seen)
                        progress sleeps)]
    (is (r/ok? result))
    (is (= 1 @refreshes))
    (is (= 2 (count @seen)))
    (is (= [:retry] (mapv :verdict @progress)))
    (is (not (:account-changed? (first @progress))) "same account, new token")))

(deftest a-non-auth-400-never-reloads
  (let [cached (atom (cred "tok-A" "acct-a")) disk (atom (cred "tok-B" "acct-b"))
        reloads (atom 0) seen (atom []) progress (atom []) sleeps (atom [])
        result (railway (source cached disk reloads)
                        (provider cached "tok-B"
                                  {:status 400
                                   :body "{\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\",\"message\":\"max_tokens: must be at most 32000\"}}"}
                                  seen)
                        progress sleeps)]
    (is (r/err? result))
    (is (= :malformed (:recovery/rail result)))
    (is (zero? @reloads) "a bad request never touches the credential")
    (is (= 1 (count @seen)))
    (is (empty? @progress))))

;; =============================================================================
;; Never loop
;; =============================================================================

(deftest a-provider-that-keeps-rejecting-new-tokens-gets-one-reload-per-episode
  (testing "each reload yields another token, the provider rejects them all:
            one reload + one retry per distinct status, then today's rail"
    (let [n (atom 0)
          cached (atom (cred "tok-0" "acct-a"))
          src (reify csrc/ICredentialSource
                (current [_] @cached)
                (reload! [_] (reset! cached (cred (str "tok-" (swap! n inc)) "acct-a"))))
          seen (atom []) progress (atom []) sleeps (atom [])
          result (railway src (provider cached "never" {:status 401 :message "revoked"} seen)
                          progress sleeps)]
      (is (r/err? result))
      (is (= :auth (:recovery/rail result)))
      (is (= 1 @n) "one reload for the 401 episode")
      (is (= 2 (count @seen)) "the call and one retry, then the :auth rail ends it"))))

(deftest a-request-without-an-oauth-source-rides-the-old-rails
  (let [seen (atom 0) sleeps (atom [])
        result (resilience/run-railway nil {:messages [] :provider :openrouter}
                                       {:attempt-fn (fn [_ _] (swap! seen inc)
                                                      (r/err :llm/call-failed {:status 429}))
                                        :max-retries 1
                                        :progress-fn (fn [_] (throw (ex-info "no progress expected" {})))
                                        :sleep-fn #(swap! sleeps conj %)})]
    (is (r/err? result))
    (is (= 2 @seen))
    (is (= 1 (count @sleeps)))))
