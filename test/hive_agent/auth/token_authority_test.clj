(ns hive-agent.auth.token-authority-test
  "Tests for the ITokenAuthority / SingleFlightAuthority refresh coordinator.
   All effect seams are injected (store/read/refresh/enrich/clock), so these
   run with no network, no disk, and no var redefinition."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.oauth :as oauth]))

(defn- valid-creds []
  {:accessToken "NEW" :refreshToken "R2"
   :expiresAt (+ (System/currentTimeMillis) 3600000)})

(defn- test-authority
  "An authority over an in-memory account store. Returns [authority ctx] where
   ctx exposes the refresh counter, the mutable store, and the clock atom."
  [& {:keys [refresh-latency-ms] :or {refresh-latency-ms 0}}]
  (let [refresh-count (atom 0)
        ;; account-key -> creds atom; expired by default so refresh triggers
        stores (atom {})
        clock  (atom 1000000)
        store-for (fn [k] (or (get @stores k)
                              (get (swap! stores update k
                                          (fn [a] (or a (atom {:accessToken "OLD"
                                                               :refreshToken "R1"
                                                               :expiresAt 0}))))
                                   k)))
        auth (oauth/make-authority
               {:profile-key-fn identity
                :store-fn        store-for
                :read-fn         (fn [store] @store)
                :enrich-fn       (fn [_ _] nil)
                :now-fn          (fn [] @clock)
                :coalesce-ms     10000
                :refresh-fn      (fn [_creds store]
                                   (swap! refresh-count inc)
                                   (when (pos? refresh-latency-ms)
                                     (Thread/sleep refresh-latency-ms))
                                   (reset! store (valid-creds))
                                   "NEW")})]
    [auth {:refresh-count refresh-count :stores stores :clock clock}]))

(deftest single-flight-coalesces-concurrent-refresh
  (testing "a burst of concurrent callers on ONE account does exactly one refresh"
    (let [[auth {:keys [refresh-count]}] (test-authority :refresh-latency-ms 60)
          results (->> (range 12)
                       (mapv (fn [_] (future (oauth/access-token auth "acct"))))
                       (mapv deref))]
      (is (= 1 @refresh-count) "single HTTP refresh for the whole herd")
      (is (every? #{"NEW"} results) "every caller gets the freshly-rotated token"))))

(deftest valid-token-skips-refresh
  (testing "access-token returns a still-valid token without refreshing"
    (let [[auth {:keys [refresh-count]}] (test-authority)]
      (oauth/access-token auth "a")     ;; first call refreshes the expired seed
      (is (= 1 @refresh-count))
      (reset! refresh-count 0)          ;; ignore the seeding refresh
      (let [tok (oauth/access-token auth "a")] ;; token now valid -> no refresh
        (is (= "NEW" tok))
        (is (= 0 @refresh-count) "valid token is served without a refresh")))))

(deftest different-accounts-refresh-in-parallel
  (testing "distinct accounts each refresh once (no cross-account coalescing)"
    (let [[auth {:keys [refresh-count]}] (test-authority)]
      (oauth/access-token auth "acct-a")
      (oauth/access-token auth "acct-b")
      (is (= 2 @refresh-count)))))

(deftest force-refresh-coalesces-within-window
  (testing "force-refresh reuses a token refreshed within the coalesce window,
            and refreshes again once the window passes"
    (let [[auth {:keys [refresh-count clock]}] (test-authority)]
      (oauth/force-refresh auth "acct")        ;; refresh #1, stamps window at t=1000000
      (is (= 1 @refresh-count))
      (swap! clock + 5000)                      ;; still inside 10s window
      (oauth/force-refresh auth "acct")         ;; coalesced -> no new refresh
      (is (= 1 @refresh-count))
      (swap! clock + 20000)                     ;; past the window
      (oauth/force-refresh auth "acct")         ;; refreshes again
      (is (= 2 @refresh-count)))))
