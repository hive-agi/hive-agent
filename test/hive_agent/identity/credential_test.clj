;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.identity.credential-test
  "Golden + property + mutation for the spawn credential.

   Three subjects, each through a unary adapter:
     run-tamper  - mint, alter ONE claim in transit (the signature kept),
                   verify. Every field must be refused. The mutants include
                   one that signs a constant, the case the AAD lesson of the
                   seal hand-off is about.
     run-decide  - the identity policy.
     run-encode  - the canonical bytes, pinned by a golden file.

   The signer is a real Ed25519 key from the JDK provider, made here for the
   test only; production custody lives in the host."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.identity.credential :as cred]))

;; =============================================================================
;; Test signer (JDK Ed25519)
;; =============================================================================

(defn- ed25519-signer [kid]
  (let [kp (.generateKeyPair (java.security.KeyPairGenerator/getInstance "Ed25519"))]
    {:kid    kid
     :sign   (fn [^bytes payload]
               (let [s (java.security.Signature/getInstance "Ed25519")]
                 (.initSign s (.getPrivate kp))
                 (.update s payload)
                 (.sign s)))
     :verify (fn [^bytes payload ^bytes sig]
               (try
                 (let [s (java.security.Signature/getInstance "Ed25519")]
                   (.initVerify s (.getPublic kp))
                   (.update s payload)
                   (.verify s sig))
                 (catch Exception _ false)))}))

(def ^:private signer (ed25519-signer "k1"))

(def ^:private now 1790000000000)

(def ^:private base-claims
  (cred/claims {:kid "k1" :agent-id "ling-a" :parent-id "coordinator:s1"
                :depth 1 :grant {:tools #{"memory"}} :issued-at-ms now
                :ttl-ms 3600000}))

(defn- b64url [^bytes b]
  (.encodeToString (.withoutPadding (java.util.Base64/getUrlEncoder)) b))

(defn- b64url-dec ^bytes [^String s] (.decode (java.util.Base64/getUrlDecoder) s))

(def ^:private altered
  "For each claim, a different value of the same type."
  {:v 2 :kid "k2" :agent-id "ling-b" :parent-id "ling-evil" :depth 0
   :grant-digest "unrestricted" :issued-at-ms (- now 1000) :expires-ms (+ now 99999999)})

(defn- tamper
  "`token` with claim `k` replaced in its payload; the signature is kept."
  [token k]
  (let [[p payload sig] (str/split token #"\." -1)
        c               (cred/parse-canonical (b64url-dec payload))]
    (str p "." (b64url (cred/canonical-bytes (assoc c k (get altered k)))) "." sig)))

;; =============================================================================
;; 1. Tamper: every field altered in transit is refused
;; =============================================================================

(defn run-tamper
  "{:field k} -> the verify outcome (:ok or the error reason) of a token
   whose claim k was altered in transit. {:field nil} verifies the untouched
   token, which must pass."
  [{:keys [field]}]
  (let [token (cred/mint signer base-claims)
        token (if field (tamper token field) token)
        res   (cred/verify signer token "ling-a:inst-1" (+ now 1000))]
    (if (:ok res) :ok (:error res))))

(defn- const-signing-run
  "Mutant: a scheme whose signature covers a constant, not the claims.
   Self-contained (never calls the subject, which is rebound to the mutant)."
  [{:keys [field]}]
  (let [const (.getBytes "hive-agent/credential/1" "UTF-8")
        sig   ((:sign signer) const)
        c     (if field (assoc base-claims field (get altered field)) base-claims)]
    (if (and ((:verify signer) const sig) (= "ling-a" (:agent-id c)))
      :ok
      :agent-mismatch)))

(def ^:private tamper-cases
  (into {:untouched {:field nil}}
        (map (fn [k] [k {:field k}]))
        cred/claim-keys))

(deftrifecta tamper-contract
  hive-agent.identity.credential-test/run-tamper
  {:golden-path "test/golden/identity/credential-tamper.edn"
   :cases       tamper-cases
   :gen         (gen/fmap (fn [k] {:field k}) (gen/elements cred/claim-keys))
   :pred        #(not= :ok %)
   :num-tests   50
   :mutations   [["signs a constant" const-signing-run]
                 ["never verifies" (constantly :bad-signature)]
                 ["always verifies" (constantly :ok)]]
   :assert      (fn []
                  (is (= :ok (run-tamper {:field nil})) "an untouched token verifies")
                  (doseq [k cred/claim-keys]
                    (is (= :bad-signature (run-tamper {:field k}))
                        (str "altering " k " in transit is refused by the signature"))))})

;; =============================================================================
;; 2. Policy
;; =============================================================================

(defn run-decide [m] (cred/decide m))

(def ^:private ok {:ok base-claims})
(def ^:private bad {:error :bad-signature})

(deftrifecta decide-contract
  hive-agent.identity.credential-test/run-decide
  {:golden-path "test/golden/identity/credential-decide.edn"
   :cases {:observe-spawned-missing {:mode :observe :claimant :spawned :verification nil}
           :observe-spawned-bad     {:mode :observe :claimant :spawned :verification bad}
           :observe-spawned-ok      {:mode :observe :claimant :spawned :verification ok}
           :observe-coordinator     {:mode :observe :claimant :coordinator :verification nil}
           :enforce-spawned-missing {:mode :enforce :claimant :spawned :verification nil}
           :enforce-spawned-bad     {:mode :enforce :claimant :spawned :verification bad}
           :enforce-spawned-ok      {:mode :enforce :claimant :spawned :verification ok}
           :enforce-coordinator     {:mode :enforce :claimant :coordinator :verification nil}
           :enforce-coordinator-bad {:mode :enforce :claimant :coordinator :verification bad}
           :enforce-unknown         {:mode :enforce :claimant :unknown :verification nil}}
   :gen (gen/hash-map :mode (gen/elements [:observe :enforce nil :bogus])
                      :claimant (gen/elements [:spawned :coordinator :unknown])
                      :verification (gen/elements [nil ok bad]))
   :pred (fn [{:keys [verified? allow?]}] (and (boolean? verified?) (boolean? allow?)))
   :num-tests 200
   :mutations [["observe refuses too"
                (fn [{:keys [claimant verification]}]
                  {:verified? (contains? verification :ok)
                   :allow? (not (and (= :spawned claimant) (not (contains? verification :ok))))
                   :anomaly nil})]
               ["a failed credential is identity"
                (fn [{:keys [verification]}]
                  {:verified? (some? verification) :allow? true :anomaly nil})]
               ["enforce refuses coordinators"
                (fn [{:keys [mode verification]}]
                  {:verified? (contains? verification :ok)
                   :allow? (not (and (= :enforce mode) (not (contains? verification :ok))))
                   :anomaly nil})]]
   :assert (fn []
             (is (true? (:allow? (run-decide {:mode :observe :claimant :spawned}))))
             (is (= :missing (:anomaly (run-decide {:mode :observe :claimant :spawned}))))
             (is (false? (:allow? (run-decide {:mode :enforce :claimant :spawned}))))
             (is (true? (:allow? (run-decide {:mode :enforce :claimant :coordinator}))))
             (is (false? (:verified? (run-decide {:mode :observe :claimant :unknown
                                                   :verification bad})))))})

(defspec failed-credential-is-never-identity 200
  (prop/for-all [mode (gen/elements [:observe :enforce nil])
                 claimant (gen/elements [:spawned :coordinator :unknown])
                 reason (gen/elements [:malformed :bad-signature :expired :agent-mismatch])]
    (false? (:verified? (cred/decide {:mode mode :claimant claimant
                                      :verification {:error reason}})))))

(defspec observe-never-refuses 200
  (prop/for-all [claimant (gen/elements [:spawned :coordinator :unknown])
                 verification (gen/elements [nil ok bad])]
    (true? (:allow? (cred/decide {:mode :observe :claimant claimant
                                  :verification verification})))))

;; =============================================================================
;; 3. Canonical bytes
;; =============================================================================

(defn run-encode [claims] (String. ^bytes (cred/canonical-bytes claims) "UTF-8"))

(def ^:private gen-claims
  (gen/hash-map :v (gen/return 1)
                :kid gen/string-alphanumeric
                :agent-id (gen/such-that seq gen/string)
                :parent-id (gen/one-of [(gen/return nil) gen/string])
                :depth gen/nat
                :grant-digest gen/string
                :issued-at-ms gen/large-integer
                :expires-ms gen/large-integer))

(deftrifecta encode-contract
  hive-agent.identity.credential-test/run-encode
  {:golden-path "test/golden/identity/credential-encode.edn"
   :cases {:base             base-claims
           :no-parent        (assoc base-claims :parent-id nil)
           :boundary-forgery (assoc base-claims :kid "k1S6:ling-b" :agent-id "")
           :unicode          (assoc base-claims :agent-id "ling-\u00e7")}
   :gen gen-claims
   :pred string?
   :num-tests 200
   :mutations [["drops parent"
                (fn [c] (String. ^bytes (cred/canonical-bytes (dissoc c :parent-id)) "UTF-8"))]
               ["unprefixed concatenation"
                (fn [c] (apply str (map #(str (get c %)) cred/claim-keys)))]]})

(defspec canonical-round-trips 300
  (prop/for-all [c gen-claims]
    (= c (cred/parse-canonical (cred/canonical-bytes c)))))

(defspec distinct-claims-distinct-bytes 300
  (prop/for-all [a gen-claims b gen-claims]
    (or (= a b)
        (not (java.util.Arrays/equals (cred/canonical-bytes a) (cred/canonical-bytes b))))))

(deftest grant-digest-is-order-free
  (is (= (cred/grant-digest {:tools #{"a" "b"} :may-spawn? false})
         (cred/grant-digest {"may-spawn?" false "tools" #{"b" "a"}}))
      "keyword/string keys and set order do not change the digest")
  (is (not= (cred/grant-digest {:tools #{"a"}}) (cred/grant-digest {:tools #{"a" "b"}})))
  (is (= "unrestricted" (cred/grant-digest nil))))

;; =============================================================================
;; Verification boundaries
;; =============================================================================

(deftest verify-boundaries
  (let [t (cred/mint signer base-claims)]
    (testing "the agent part of the caller id must match"
      (is (:ok (cred/verify signer t "ling-a" (+ now 1))))
      (is (= :agent-mismatch (:error (cred/verify signer t "ling-b:inst" (+ now 1)))))
      (is (= :agent-mismatch (:error (cred/verify signer t nil (+ now 1))))))
    (testing "expiry and issue time"
      (is (= :expired (:error (cred/verify signer t "ling-a" (:expires-ms base-claims)))))
      (is (= :not-yet-valid (:error (cred/verify signer t "ling-a" (- now 3600000))))))
    (testing "another key with the same kid"
      (is (= :bad-signature (:error (cred/verify (ed25519-signer "k1") t "ling-a" (+ now 1))))))
    (testing "garbage never throws"
      (doseq [junk [nil "" "hac1" "hac1.." "hac1.!!.!!" "x.y.z" 42 (str t "x")]]
        (is (contains? (cred/verify signer junk "ling-a" now) :error) (pr-str junk))))))
