(ns hive-agent.auth.auth-code-listener-facet-test
  "Facets for hive-agent.auth.auth-code-listener, from its contracts:
   classify-callback over callbacks drawn to reach every branch, and
   parse-query-string over queries built from fixture pairs. No socket is
   bound."
  (:require [clojure.string :as str]
            [hive-agent.auth.auth-code-listener :as acl]
            [hive-schemas.test :refer [deftrifecta-from-schema]])
  (:import [java.net URLEncoder]))

(def ^:private Callback
  "Callback params with fixture values, so the provider-error, missing-code,
   state-mismatch and ok branches are all reached."
  [:map
   ["code" {:optional true} [:enum "code-fixture"]]
   ["state" {:optional true} [:enum "state-a" "state-b"]]
   ["error" {:optional true} [:enum "access_denied"]]])

(defn- expected [params state]
  (cond (get params "error")                :auth.callback/provider-error
        (not (get params "code"))           :auth.callback/missing-code
        (not= state (get params "state"))   :auth.callback/state-mismatch
        :else                               :ok))

(deftrifecta-from-schema classify-callback
  hive-agent.auth.auth-code-listener/classify-callback
  {:in              [:cat Callback [:enum "state-a"]]
   :out             acl/CallbackResult
   :rel             (fn [[params state] out]
                      (let [want (expected params state)]
                        (if (= :ok want)
                          (= {:ok {:code "code-fixture" :state state}} out)
                          (= want (:error out)))))
   :classify        (fn [[params state] _] (expected params state))
   :classify-domain #{:ok :auth.callback/provider-error :auth.callback/missing-code
                      :auth.callback/state-mismatch}
   :classify-floor  3
   :num-tests       300})

(defn- encode [s] (URLEncoder/encode ^String s "UTF-8"))

(defn- pair [[k v]] (str (encode k) "=" (encode v)))

(def ^:private Query
  "A query string built from distinct-keyed pairs, each side URL-encoded."
  [:string {:gen/schema [:map-of [:string {:min 1}] :string]
            :gen/fmap   (fn [m] (str/join "&" (map pair m)))}])

(deftrifecta-from-schema parse-query-string
  hive-agent.auth.auth-code-listener/parse-query-string
  {:in        [:cat Query]
   :out       acl/CallbackParams
   ;; decoding inverts the encoding: every parsed pair re-encodes to a pair
   ;; of the query, and there are as many pairs as the query has
   :rel       (fn [[q] out]
                (and (= (count out) (if (str/blank? q) 0 (inc (count (filter #{\&} q)))))
                     (every? #(str/includes? (str "&" q "&") (str "&" (pair %) "&")) out)))
   :num-tests 200})
