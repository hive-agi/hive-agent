(ns hive-agent.auth.kimi-auth-test
  "Facets for the pure half of hive-agent.auth.kimi: the expiry policy and
   the refresh-response merge, over fixture credentials. No CLI file is read,
   no lock taken, no endpoint called."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.auth.kimi :as km]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private Creds
  "Fixture credentials: token present or blank, expiry present or absent.
   Weighted toward a usable token with an expiry, so both answers of
   needs-refresh? are drawn often."
  [:map
   [:access_token [:or [:enum "access-fixture"] [:enum "access-fixture"] [:enum ""]]]
   [:refresh_token {:optional true} [:enum "refresh-fixture"]]
   [:expires_at [:or [:int {:min 0 :max 2000}] [:int {:min 0 :max 2000}] :nil]]])

(deftrifecta-from-schema needs-refresh?
  hive-agent.auth.kimi/needs-refresh?
  {:in              [:cat Creds [:int {:min 0 :max 2000}]]
   :out             :boolean
   ;; spelled out: no token, no expiry, or expiring within the margin. The
   ;; margin is inclusive: expiring exactly at now + margin refreshes.
   :rel             (fn [[c now] out]
                      (= out (or (empty? (:access_token c))
                                 (not (number? (:expires_at c)))
                                 (<= (* 1000 (:expires_at c))
                                     (+ (* 1000 now) (* 1000 km/refresh-margin-seconds))))))
   :classify        (fn [_ out] out)
   :classify-domain #{true false}
   :classify-floor  10
   :num-tests       300})

(def ^:private Response
  [:map
   [:access_token [:enum "access-new"]]
   [:refresh_token [:enum "refresh-new"]]
   [:expires_in [:int {:min 1 :max 100000}]]])

(deftrifecta-from-schema merge-refreshed
  hive-agent.auth.kimi/merge-refreshed
  {:in        [:cat Creds Response [:int {:min 0 :max 2000000000}]]
   :out       [:map [:access_token :string] [:refresh_token :string] [:expires_at number?]]
   :rel       (fn [[c resp now] out]
                (and (= "access-new" (:access_token out))
                     (= "refresh-new" (:refresh_token out))
                     (= (+ now (:expires_in resp)) (:expires_at out))
                     ;; stored keys the response does not carry survive
                     (every? (fn [[k v]] (= v (get out k)))
                             (dissoc c :access_token :refresh_token :expires_at))))
   :num-tests 200})

(deftest an-unusable-refresh-response-throws-invalid-refresh
  (doseq [resp [{} {:access_token "a"} {:access_token "a" :refresh_token "r" :expires_in 0}]]
    (is (= :kimi/invalid-refresh
           (:error (ex-data (try (km/merge-refreshed {} resp 0) (catch Exception e e))))))))
