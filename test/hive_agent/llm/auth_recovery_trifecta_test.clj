(ns hive-agent.llm.auth-recovery-trifecta-test
  "Trifecta (golden + property + mutation) for the pure auth-recovery
   classifier, hive-agent.llm.auth-recovery/action, plus properties of the
   fingerprint and the decision.

   Contract: 401/403/429 always reload; another 4xx reloads only when it names
   an auth or quota cause; a 400 bad request, a 5xx and a status-less failure
   never reload. A fingerprint never carries the token, and `decide` retries
   only on a change it has not tried."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.auth-recovery :as ar]))

(def ^:private original-action
  "The real classifier, captured before any mutant replaces the var."
  ar/action)

(defn- reload-every-4xx
  "Mutant: reloads on any 4xx, a bad request included."
  [err]
  (let [s (:status err)]
    (if (and (integer? s) (<= 400 s 499)) :reload (original-action err))))

(defn- ignore-429
  "Mutant: the pre-fix behaviour, a 429 never reloads."
  [err]
  (if (= 429 (:status err)) :none (original-action err)))

(defn- body-blind
  "Mutant: reads only the status, never the body."
  [err]
  (original-action (select-keys err [:status])))

(def gen-err
  (gen/fmap #(into {} (remove (comp nil? val)) %)
            (gen/hash-map
             :status (gen/one-of [(gen/return nil) (gen/choose 100 599)
                                  (gen/elements [400 401 403 404 409 413 422 429])])
             :provider-error-type (gen/elements [nil "invalid_request_error" "authentication_error"
                                                 "permission_error" "rate_limit_error" "not_found_error"])
             :body (gen/one-of [(gen/return nil) gen/string-alphanumeric
                                (gen/elements ["max_tokens too large" "prompt is too long"
                                               "OAuth token has been revoked" "usage limit seven_day"])])
             :message (gen/one-of [(gen/return nil) gen/string-alphanumeric]))))

(deftrifecta auth-recovery-action
  hive-agent.llm.auth-recovery/action
  {:golden-path "test/golden/llm/auth-recovery-action.edn"
   :cases       {:status-401              {:status 401 :message "revoked"}
                 :status-403              {:status 403}
                 :status-429-bare         {:status 429}
                 :status-429-seven-day    {:status 429 :claim "seven_day"
                                           :body "{\"error\":{\"type\":\"rate_limit_error\"}}"}
                 :status-400-bad-request  {:status 400 :provider-error-type "invalid_request_error"
                                           :body "max_tokens: must be at most 32000"}
                 :status-400-names-oauth  {:status 400 :body "OAuth token has expired"}
                 :status-404              {:status 404 :body "model not found"}
                 :status-422-quota        {:status 422 :body "monthly quota exhausted"}
                 :status-500              {:status 500 :body "unauthorized"}
                 :no-status               {:message "handler error"}
                 :evidence-only-status    {:evidence {:status 401}}}
   :gen         gen-err
   :pred        #{:reload :none}
   :num-tests   300
   :mutations   [["every 4xx reloads"   reload-every-4xx]
                 ["429 never reloads"   ignore-429]
                 ["body blind"          body-blind]]})

(defspec only-4xx-ever-reloads 300
  (prop/for-all [err gen-err]
    (or (= :none (ar/action err))
        (<= 400 (:status err) 499))))

(defspec statuses-401-403-429-always-reload 200
  (prop/for-all [err gen-err s (gen/elements [401 403 429])]
    (= :reload (ar/action (assoc err :status s)))))

(defspec a-fingerprint-never-carries-its-token 200
  (prop/for-all [tok (gen/such-that #(>= (count %) 8) gen/string-alphanumeric 50)
                 account gen/string-alphanumeric]
    (let [fp (ar/fingerprint {:token tok :expires-at 1 :account account})]
      (and (not (str/includes? (pr-str (dissoc fp :account)) tok))
           (= ar/token-hash-chars (count (:token-hash fp)))))))

(defspec decide-retries-only-on-an-untried-change 200
  (prop/for-all [a gen/string-alphanumeric b gen/string-alphanumeric tried? gen/boolean]
    (let [before (ar/fingerprint {:token (str "x" a)})
          after  (ar/fingerprint {:token (str "x" b)})
          tried  (if tried? #{after} #{})]
      (= (ar/decide before after tried)
         (if (and (not= before after) (not tried?)) :retry :fall-through)))))

(deftest nothing-after-the-reload-never-retries
  (is (= :fall-through (ar/decide (ar/fingerprint {:token "t1"}) nil #{}))))
