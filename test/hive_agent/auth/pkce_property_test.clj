(ns hive-agent.auth.pkce-property-test
  "Property-based tests for hive-agent.auth.pkce.

   Layer-1 (pure) — no I/O, deterministic given the test.check seed.
   Per Stratified-Design and CPPB
, these tests live at the slowest-changing
   stratum: they must not regress when higher layers (FSM, listener,
   exchanger) change shape. Validates invariants too tedious to express
   as example-based tests:

     - base64url alphabet purity (RFC 4648 §5: no '+' '/' '=')
     - challenge-s256 determinism over arbitrary verifiers
     - distinct verifiers diverge to distinct challenges
     - generate-verifier output shape (43 chars, base64url alphabet)
     - build-authorize-url URL-encodes redirect-uri colons + slashes"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.auth.pkce :as pkce]))

(def ^:private base64url-charset
  "Set of legal RFC 4648 §5 base64url chars (no padding)."
  (set "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"))

(defn ^:private all-base64url? [^String s]
  (every? base64url-charset s))

(def ^:private gen-bytes
  "Generator: byte arrays of length 1..256."
  (gen/fmap byte-array (gen/vector (gen/choose -128 127) 1 256)))

(def ^:private gen-fresh-verifier
  "Generator: each draw produces a fresh PKCE verifier from
   SecureRandom. We don't shrink the verifier itself — the property
   under test is structural, not value-dependent."
  (gen/fmap (fn [_] (pkce/generate-verifier))
            (gen/return :draw)))

(defspec base64url-alphabet-pure 100
  (prop/for-all [bs gen-bytes]
                (let [encoded (pkce/base64url bs)]
                  (and (all-base64url? encoded)
                       (not (str/includes? encoded "="))))))

(defspec challenge-s256-deterministic 100
  (prop/for-all [v gen-fresh-verifier]
                (= (pkce/challenge-s256 v)
                   (pkce/challenge-s256 v))))

(defspec challenge-s256-shape 100
  (prop/for-all [v gen-fresh-verifier]
                (let [c (pkce/challenge-s256 v)]
                  (and (= 43 (count c))
                       (all-base64url? c)))))

(defspec generated-verifier-shape 100
  (prop/for-all [_ (gen/return :draw)]
                (let [v (pkce/generate-verifier)]
                  (and (string? v)
                       (= 43 (count v))
                       (all-base64url? v)))))

(defspec distinct-verifiers-yield-distinct-challenges 50
  (prop/for-all [_ (gen/return :draw)]
                (let [v1 (pkce/generate-verifier)
                      v2 (pkce/generate-verifier)]
                  (or (= v1 v2)
                      (not= (pkce/challenge-s256 v1)
                            (pkce/challenge-s256 v2))))))

(defspec authorize-url-encodes-loopback-redirect 50
  (prop/for-all [port (gen/choose 1024 65535)]
                (let [redirect (pkce/loopback-redirect-uri port)
                      url (pkce/build-authorize-url
                           {:authorize-url  "https://x.test/oauth"
                            :client-id      "C"
                            :redirect-uri   redirect
                            :scopes         []
                            :state          "S"
                            :code-challenge "Q"})]
                  (and (str/includes? url "redirect_uri=")
                       (str/includes? url "%3A%2F%2Flocalhost%3A")
                       (str/includes? url "%2Fcallback")))))

(defspec generate-state-shape 100
  (prop/for-all [_ (gen/return :draw)]
                (let [s (pkce/generate-state)]
                  (and (= 43 (count s))
                       (all-base64url? s)))))
