(ns hive-agent.auth.oauth-facet-test
  "Facets for hive-agent.auth.oauth: token-expired? from its contract, and a
   golden over a SingleFlightAuthority whose every seam is injected (an
   in-memory credential map, a counting refresh, a fixed clock). No
   credentials file is read and no token endpoint is called."
  (:require [hive-agent.auth.oauth :as oa]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private far-past 1000)
(def ^:private far-future 99999999999999)

(deftrifecta-from-schema token-expired?
  hive-agent.auth.oauth/token-expired?
  {:in              [:cat [:map [:expiresAt [:enum nil far-past far-future]]]]
   :out             :boolean
   ;; no expiry counts as expired; otherwise compare with the wall clock
   :rel             (fn [[c] out] (= out (not= far-future (:expiresAt c))))
   :classify        (fn [_ out] out)
   :classify-domain #{true false}
   :classify-floor  10
   :num-tests       200})

(defn- authority-trace
  "access-token, force-refresh and reread over injected seams."
  []
  (let [creds     (atom {:accessToken "access-expired" :refreshToken "refresh-fixture"
                         :expiresAt far-past})
        refreshes (atom 0)
        clears    (atom 0)
        now       (atom 1000000)
        auth      (oa/make-authority
                   {:profile-key-fn (constantly "fixture")
                    :store-fn       (constantly ::store)
                    :read-fn        (fn [_] @creds)
                    :refresh-fn     (fn [_ _]
                                      (let [n (swap! refreshes inc)
                                            t (str "access-refreshed-" n)]
                                        (reset! creds {:accessToken t :expiresAt far-future})
                                        t))
                    :enrich-fn      (fn [_ _] nil)
                    :clear-fn       (fn [_] (swap! clears inc))
                    :now-fn         #(deref now)
                    :coalesce-ms    10000})
        first-tok (oa/access-token auth nil)
        again     (oa/access-token auth nil)
        coalesced (oa/force-refresh auth nil)
        _         (swap! now + 20000)
        forced    (oa/force-refresh auth nil)
        reread    (oa/reread auth nil)]
    {:expired-then-refreshed first-tok
     :cached-while-valid     again
     :force-within-window    coalesced
     :force-after-window     forced
     :reread                 reread
     :refreshes              @refreshes
     :clears                 @clears}))

(deftest-golden single-flight-authority-over-injected-seams
  "test/golden/auth/oauth-authority.edn"
  (authority-trace))
