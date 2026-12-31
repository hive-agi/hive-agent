(ns hive-agent.auth.profile-fetch-test
  "Facets for hive-agent.auth.profile-fetch. needs-enrichment? is pure;
   fetch! is an HTTP GET with no injected transport, so it is not driven
   here (no real endpoint is ever called from tests)."
  (:require [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private Creds
  "Fixture credentials with each enrichment field set or nil, so a fully
   enriched map (one case in eight) is drawn often enough."
  [:map
   [:accessToken [:enum "access-fixture"]]
   [:hasExtraUsageEnabled [:maybe [:enum true]]]
   [:rateLimitTier [:maybe [:enum "tier-fixture"]]]
   [:organizationUuid [:maybe [:enum "org-fixture"]]]])

(deftrifecta-from-schema needs-enrichment?
  hive-agent.auth.profile-fetch/needs-enrichment?
  {:in              [:cat Creds]
   :out             :boolean
   ;; any of the three cached fields missing (or nil) means fetch again
   :rel             (fn [[c] out]
                      (= out (not (and (some? (:hasExtraUsageEnabled c))
                                       (some? (:rateLimitTier c))
                                       (some? (:organizationUuid c))))))
   :classify        (fn [_ out] out)
   :classify-domain #{true false}
   :classify-floor  10
   :num-tests       300})
