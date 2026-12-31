(ns hive-agent.auth.profile-test
  "Facets for hive-agent.auth.profile. The test JVM's user.home is the temp
   test home (:test alias), so default-profile paths never reach a real
   login; named profiles are only ever written there. forget-profile!'s
   refusals are pure."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.profile :as pr]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]))

(deftrifecta-from-schema profile-path
  hive-agent.auth.profile/profile-path
  {:in              [:cat [:maybe [:enum "default" "work" "background"]]]
   :out             :string
   :rel             (fn [[n] out]
                      (if (or (nil? n) (= "default" n))
                        (= out (cs/default-credentials-path))
                        (= out (str (pr/accounts-dir) "/" n ".json"))))
   :classify        (fn [[n] _] (if (#{nil "default"} n) :default :named))
   :classify-domain #{:default :named}
   :classify-floor  10
   :num-tests       200})

(deftest-golden forget-refuses-default-and-blank
  "test/golden/auth/profile-forget-refusals.edn"
  {:default (pr/forget-profile! "default")
   :blank   (:error (pr/forget-profile! "  "))})

(deftest store-for-profile-is-memoized-per-name
  (is (identical? (pr/store-for-profile "fixture-a") (pr/store-for-profile "fixture-a")))
  (is (not (identical? (pr/store-for-profile "fixture-a") (pr/store-for-profile "fixture-b"))))
  (pr/invalidate-cache! "fixture-a")
  (pr/invalidate-cache! "fixture-b"))

(deftest list-profiles-starts-with-default
  (let [ps (pr/list-profiles)]
    (is (= "default" (:name (first ps))))
    (is (every? #(str/ends-with? (:path %) ".json") ps))))
