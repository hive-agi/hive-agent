(ns hive-agent.llm.resilience-auth-test
  "The :auth recovery rail: a 401 (token revoked by a Claude Code /login that
   rotated the credentials file under us) drops the token cache, re-reads the
   credentials and retries ONCE; only a second 401 fails with :auth. A herd of
   concurrent 401s on one account causes exactly one re-read.

   DIP: the rail receives an ITokenAuthority through `:token-authority`. The
   authorities here are (a) the real SingleFlightAuthority built over an
   in-memory cache/disk pair through its injected seams and (b) a recording
   reify stub. No var is redefined."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.oauth :as oauth]
            [hive-agent.llm.resilience :as resilience]
            [hive-dsl.result :as r])
  (:import [java.util.concurrent CountDownLatch TimeUnit]))

;; =============================================================================
;; Fixtures — an in-memory credentials world
;; =============================================================================

(defn- creds [token]
  {:accessToken token :refreshToken (str "rt-" token)
   :expiresAt (+ (System/currentTimeMillis) 3600000)})

(defn- world
  "A cache that still holds the REVOKED token and a disk that already holds the
   FRESH one (what /login leaves behind). Returns [authority counters]."
  []
  (let [disk     (atom (creds "FRESH"))
        cache    (atom (creds "REVOKED"))
        counters {:disk-reads (atom 0) :clears (atom 0) :refreshes (atom 0)}
        auth     (oauth/make-authority
                  {:profile-key-fn (fn [pn] (or pn "default"))
                   :store-fn       (constantly :store)
                   :read-fn        (fn [_] (or @cache
                                               (do (swap! (:disk-reads counters) inc)
                                                   (reset! cache @disk))))
                   :clear-fn       (fn [_] (swap! (:clears counters) inc) (reset! cache nil))
                   :refresh-fn     (fn [_ _] (swap! (:refreshes counters) inc) nil)
                   :enrich-fn      (fn [_ _] nil)
                   :coalesce-ms    10000})]
    [auth counters]))

(defn- provider-accepting
  "attempt-fn of a provider that accepts only `valid-token`. Each call
   resolves its Bearer token through the authority, as prepare-request does."
  [auth valid-token calls]
  (fn [_provider _params]
    (swap! calls inc)
    (let [tok (oauth/access-token auth nil)]
      (if (= tok valid-token)
        (r/ok {:content (str "ok with " tok)})
        (r/err :llm/call-failed
               {:status  401
                :message "Anthropic API error: 401 authentication_error: OAuth access token has been revoked"})))))

(defn- railway [auth attempt-fn]
  (resilience/run-railway nil {:messages []}
                          {:attempt-fn      attempt-fn
                           :agent-id        "test-ling"
                           :token-authority auth
                           :sleep-fn        (fn [_] nil)}))

(deftest connection-rail-waits-through-short-dns-blip
  (let [calls (atom 0)
        sleeps (atom [])
        result (resilience/run-railway
                nil {:messages []}
                {:attempt-fn (fn [_ _] (swap! calls inc)
                               (r/err :llm/call-failed
                                      {:error/type :connection :status nil
                                       :message "UnknownHostException"}))
                 :budgets {:overloaded 1}
                 :sleep-fn #(swap! sleeps conj %)
                 :connection-min-wait-ms 60000})]
    (is (r/err? result))
    (is (>= (reduce + @sleeps) 60000))
    (is (>= @calls 3))
    (is (= :overloaded (:recovery/rail result)))))

(deftest connection-recovery-can-succeed-after-the-original-attempt-limit
  (let [calls (atom 0)
        sleeps (atom [])
        result (resilience/run-railway
                nil {:messages []}
                {:attempt-fn (fn [_ _]
                               (if (= 3 (swap! calls inc))
                                 (r/ok {:answer "resolved"})
                                 (r/err :llm/call-failed {:error/type :connection})))
                 :budgets {:overloaded 1}
                 :sleep-fn #(swap! sleeps conj %)
                 :connection-min-wait-ms 60000})]
    (is (r/ok? result))
    (is (= 3 @calls))
    (is (>= (reduce + @sleeps) 60000))))

;; =============================================================================
;; Tests
;; =============================================================================

(deftest revoked-token-is-reread-and-the-retry-succeeds
  (testing "first call 401s on the cached revoked token; the rail clears the
            cache, re-reads the fresh token and the single retry succeeds"
    (let [[auth {:keys [disk-reads clears refreshes]}] (world)
          calls  (atom 0)
          result (railway auth (provider-accepting auth "FRESH" calls))]
      (is (r/ok? result))
      (is (= "ok with FRESH" (:content (:ok result))))
      (is (= 2 @calls) "one failed call + exactly one retry")
      (is (= 1 @clears) "cache dropped once")
      (is (= 1 @disk-reads) "credentials re-read once")
      (is (zero? @refreshes) "a valid re-read token never triggers a refresh POST"))))

(deftest second-401-fails-on-the-auth-rail
  (testing "when the re-read token is rejected too, the call fails with :auth
            after exactly one retry"
    (let [[auth {:keys [clears]}] (world)
          calls  (atom 0)
          result (railway auth (provider-accepting auth "NEVER" calls))]
      (is (r/err? result))
      (is (= :auth (:recovery/rail result)))
      (is (= :auth (:error/type result)))
      (is (true? (:recovery/exhausted result)))
      (is (= 2 @calls) "retried once, not more")
      (is (= 1 @clears)))))

(deftest rail-goes-through-the-injected-port
  (testing "the rail asks the injected ITokenAuthority for the re-read, with the
            request's profile; a nil re-read is terminal on :auth"
    (let [seen  (atom [])
          stub  (reify oauth/ITokenAuthority
                  (access-token [_ _] nil)
                  (force-refresh [_ _] (throw (ex-info "rail must not force-refresh" {})))
                  (reread [_ pn] (swap! seen conj pn) nil))
          calls (atom 0)
          result (resilience/run-railway
                  nil {:messages [] :profile "acct-b"}
                  {:attempt-fn      (fn [_ _] (swap! calls inc)
                                      (r/err :llm/call-failed {:status 401 :message "revoked"}))
                   :token-authority stub
                   :sleep-fn        (fn [_] nil)})]
      (is (= ["acct-b"] @seen))
      (is (= 1 @calls) "no credentials after re-read → no blind retry")
      (is (= :auth (:recovery/rail result)))
      (is (= :auth-unrecoverable (:recovery/exhausted result))))))

(deftest herd-of-401s-does-one-reread
  (testing "N lings that 401 together on one account cause ONE cache drop +
            re-read and zero refresh exchanges; every ling's retry succeeds"
    (let [[auth {:keys [disk-reads clears refreshes]}] (world)
          n      12
          gate   (CountDownLatch. n)
          ling   (fn []
                   (let [first? (atom true)
                         calls  (atom 0)
                         ok-fn  (provider-accepting auth "FRESH" calls)]
                     (railway auth
                              (fn [p params]
                                (if (compare-and-set! first? true false)
                                  ;; every ling holds its revoked-token 401
                                  ;; until all N have one: a true herd
                                  (do (.countDown gate)
                                      (.await gate 5 TimeUnit/SECONDS)
                                      (r/err :llm/call-failed
                                             {:status 401 :message "OAuth access token has been revoked"}))
                                  (ok-fn p params))))))
          results (->> (range n) (mapv (fn [_] (future (ling)))) (mapv deref))]
      (is (every? r/ok? results))
      (is (= 1 @clears) "one cache drop for the whole herd")
      (is (= 1 @disk-reads) "one credentials re-read for the whole herd")
      (is (zero? @refreshes) "no refresh exchange at all"))))
