(ns hive-agent.runtime.subscription-oauth-golden-test
  "Golden: the vendor CLI owns its own OAuth, so every launch plan must leave
   that credential path WRITABLE and point the vendor's auth env var at it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.runtime.claude :as claude]
            [hive-agent.runtime.codex :as codex]
            [hive-agent.runtime.kimi :as kimi]))

(def owned-session "00000000-0000-4000-8000-000000000001")

(def providers
  "Provider behaviour as data. A new subscription adds a row, not a branch.

   :writable is [host-path mount-path] for every path the native CLI rewrites
   during a token refresh."
  [{:provider    :claude
    :plan        (fn [paths] (claude/launch-plan (assoc paths :session-id owned-session)))
    :paths       {:binary "/native/claude" :profile "/private/profile"
                  :home "/home/operator" :claude-home "/home/operator/.claude"
                  :workspace "/projects/owned"}
    :writable    [["/home/operator/.claude" "/home/operator/.claude"]]
    :auth-env    ["CLAUDE_CONFIG_DIR" "/home/operator/.claude"]
    :binary-bind ["/native/claude" "/tmp/hive-runtime/claude"]}

   {:provider    :codex
    :plan        codex/launch-plan
    :paths       {:binary "/native/codex" :profile "/private/profile"
                  :home "/home/operator" :codex-home "/home/operator/.codex"
                  :workspace "/projects/owned"}
    :writable    [["/home/operator/.codex" "/home/operator/.codex"]]
    :auth-env    ["CODEX_HOME" "/home/operator/.codex"]
    :binary-bind ["/native/codex" "/tmp/hive-runtime/codex"]}

   {:provider    :kimi
    :plan        kimi/launch-plan
    :paths       {:binary "/native/kimi" :profile "/private/profile"
                  :home "/home/operator" :oauth "/native/oauth"
                  :credentials "/native/credentials" :workspace "/projects/owned"}
    :writable    [["/native/oauth" "/tmp/hive-runtime/oauth"]
                  ["/native/credentials" "/tmp/hive-runtime/credentials"]]
    :auth-env    ["KIMI_CODE_HOME" "/tmp/hive-runtime"]
    :binary-bind ["/native/kimi" "/tmp/hive-runtime/kimi"]}])

(defn- triples [argv]
  (into #{} (map vec) (partition 3 1 argv)))

(defn- bound-writable? [argv [src dst]]
  (contains? (triples argv) ["--bind" src dst]))

(defn- bound-read-only? [argv [src dst]]
  (contains? (triples argv) ["--ro-bind" src dst]))

(defn- setenv? [argv [k v]]
  (contains? (triples argv) ["--setenv" k v]))

(defn- downgrade-bind
  "Mutant argv: the named credential bind made read-only."
  [argv [src dst]]
  (loop [out [] xs (vec argv)]
    (cond
      (empty? xs)
      out

      (= ["--bind" src dst] (vec (take 3 xs)))
      (recur (into out ["--ro-bind" src dst]) (subvec xs 3))

      :else
      (recur (conj out (first xs)) (subvec xs 1)))))

(defn- argv-of [{:keys [plan paths]}] (:argv (plan paths)))

(deftest every-provider-keeps-its-oauth-writable
  (doseq [{:keys [provider writable] :as p} providers]
    (testing (str provider ": native token refresh must be able to write")
      (let [argv (argv-of p)]
        (doseq [pair writable]
          (is (bound-writable? argv pair)
              (str provider " must bind " (first pair) " read-write"))
          (is (not (bound-read-only? argv pair))
              (str provider " must not bind " (first pair) " read-only")))))))

(deftest every-provider-points-its-auth-env-at-the-credential-path
  (doseq [{:keys [provider auth-env] :as p} providers]
    (testing (str provider ": the CLI must be told where its credentials are")
      (is (setenv? (argv-of p) auth-env)))))

(deftest the-vendor-binary-is-never-writable
  (doseq [{:keys [provider binary-bind] :as p} providers]
    (testing (str provider ": the binary is read-only")
      (let [argv (argv-of p)]
        (is (bound-read-only? argv binary-bind))
        (is (not (bound-writable? argv binary-bind)))))))

(deftest no-provider-leaks-an-api-key-into-the-sandbox
  (doseq [{:keys [provider plan paths]} providers]
    (testing (str provider ": subscription auth only, never a key")
      (let [{:keys [argv environment-keys]} (plan paths)]
        (is (not-any? #{"ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN" "OPENAI_API_KEY"
                        "MOONSHOT_API_KEY" "KIMI_API_KEY" "LD_PRELOAD"}
                      environment-keys))
        (is (not-any? #{"ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN" "OPENAI_API_KEY"
                        "MOONSHOT_API_KEY" "KIMI_API_KEY"}
                      argv))))))

(deftest a-read-only-credential-bind-is-caught
  ;; Teeth: the mutant these golden cases exist to fail. Without it a silent
  ;; --bind to --ro-bind regression leaves the whole suite green.
  (doseq [{:keys [provider writable] :as p} providers]
    (testing (str provider ": downgrading the credential bind fails the golden")
      (let [argv (argv-of p)]
        (doseq [pair writable]
          (let [mutant (downgrade-bind argv pair)]
            (is (not= argv mutant) "the mutation must actually change the plan")
            (is (not (bound-writable? mutant pair)))
            (is (bound-read-only? mutant pair))))))))
