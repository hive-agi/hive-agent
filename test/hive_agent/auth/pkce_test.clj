(ns hive-agent.auth.pkce-test
  "Pure-layer tests — PKCE primitives, base64url, authorize-URL."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-agent.auth.pkce :as pkce]))

(deftest base64url-no-pad
  (testing "Encoding strips trailing '=' padding"
    (is (not (str/ends-with? (pkce/base64url (.getBytes "x"))    "=")))
    (is (not (str/ends-with? (pkce/base64url (.getBytes "xy"))   "=")))
    (is (not (str/ends-with? (pkce/base64url (.getBytes "xyz"))  "="))))
  (testing "Encoding uses url-safe alphabet (no '+' or '/')"
    (let [encoded (pkce/base64url (byte-array (range 256)))]
      (is (not (str/includes? encoded "+")))
      (is (not (str/includes? encoded "/"))))))

(deftest verifier-shape
  (testing "Generated verifier is 43 chars (32 random bytes → base64url no pad)"
    (let [v (pkce/generate-verifier)]
      (is (string? v))
      (is (= 43 (count v)))))
  (testing "Two consecutive calls return distinct values"
    (is (not= (pkce/generate-verifier) (pkce/generate-verifier)))))

(deftest challenge-deterministic
  (testing "Challenge is a deterministic function of verifier"
    (let [v (pkce/generate-verifier)]
      (is (= (pkce/challenge-s256 v) (pkce/challenge-s256 v)))))
  (testing "Different verifiers yield different challenges"
    (let [v1 (pkce/generate-verifier)
          v2 (pkce/generate-verifier)]
      (is (not= (pkce/challenge-s256 v1) (pkce/challenge-s256 v2)))))
  (testing "Challenge is a 43-char base64url string (SHA-256 = 32 bytes)"
    (let [c (pkce/challenge-s256 (pkce/generate-verifier))]
      (is (= 43 (count c))))))

(deftest state-distinct-from-verifier
  (testing "State is independent of verifier (no leak path)"
    (is (not= (pkce/generate-verifier) (pkce/generate-state)))))

(deftest loopback-redirect
  (is (= "http://localhost:0/callback"     (pkce/loopback-redirect-uri 0)))
  (is (= "http://localhost:54321/callback" (pkce/loopback-redirect-uri 54321))))

(deftest authorize-url-shape
  (testing "Required params present and url-encoded"
    (let [url (pkce/build-authorize-url
               {:authorize-url  "https://claude.ai/oauth/authorize"
                :client-id      "client-A"
                :redirect-uri   "http://localhost:8000/callback"
                :scopes         ["a:b" "c:d"]
                :state          "the-state"
                :code-challenge "the-challenge"})]
      (is (str/includes? url "response_type=code"))
      (is (str/includes? url "client_id=client-A"))
      (is (str/includes? url "redirect_uri=http%3A%2F%2Flocalhost%3A8000%2Fcallback"))
      (is (str/includes? url "scope=a%3Ab+c%3Ad"))   ;; space → '+', ':' → %3A
      (is (str/includes? url "state=the-state"))
      (is (str/includes? url "code_challenge=the-challenge"))
      (is (str/includes? url "code_challenge_method=S256"))
      (is (str/starts-with? url "https://claude.ai/oauth/authorize?"))))
  (testing "Existing query string in authorize-url is preserved"
    (let [url (pkce/build-authorize-url
               {:authorize-url  "https://x.test/oauth?foo=bar"
                :client-id      "C" :redirect-uri "U"
                :scopes         [] :state "S" :code-challenge "Q"})]
      (is (str/includes? url "?foo=bar&"))))
  (testing "Extra params merged after standard ones"
    (let [url (pkce/build-authorize-url
               {:authorize-url  "https://x.test/oauth"
                :client-id      "C" :redirect-uri "U"
                :scopes         [] :state "S" :code-challenge "Q"
                :extra-params   {:login_hint "user@example.com"}})]
      (is (str/includes? url "login_hint=user%40example.com")))))

(deftest fresh-pkce-bundle-cofx
  (testing "Bundle has all three keys, all non-blank, all distinct"
    (let [{:keys [verifier challenge state]} (pkce/fresh-pkce-bundle)]
      (is (string? verifier))
      (is (string? challenge))
      (is (string? state))
      (is (not (str/blank? verifier)))
      (is (not (str/blank? challenge)))
      (is (not (str/blank? state)))
      (is (not= verifier challenge))
      (is (not= verifier state))
      (is (not= challenge state))))
  (testing "Bundle's challenge matches sha256 of its verifier"
    (let [{:keys [verifier challenge]} (pkce/fresh-pkce-bundle)]
      (is (= challenge (pkce/challenge-s256 verifier))))))
