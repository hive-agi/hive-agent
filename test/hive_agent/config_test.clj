(ns hive-agent.config-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.config :as config]
            [hive-agent.loop.core :as loop-core]
            [hive-di.testing :as dit]
            [hive-dsl.result :as r]))

;; Auto-generated property + mutation tests
(dit/defconfig-tests AgentLoopConfig config/AgentLoopConfig-fields
  :num-tests 50)

;; Manual tests
(deftest defaults-resolve-correctly
  (let [result (config/resolve-AgentLoopConfig {} {:env-fn (constantly nil)})]
    (is (r/ok? result))
    (when (r/ok? result)
      (let [cfg (:ok result)]
        ;; Assert against the SOURCE, not a copy of it. This test previously
        ;; hardcoded "moonshotai/kimi-k2.5"; the default was later bumped and
        ;; the test became a failing restatement of a stale value rather than
        ;; a check that resolution returns the declared default.
        (is (= config/default-model (:model cfg)))
        (is (= 250 (:max-turns cfg)))
        (is (= 6000 (:token-budget cfg)))
        (is (= "default" (:preset cfg)))
        (testing "context strategy defaults to raw history, measured 2026-09-14"
          ;; Per-turn KG compression passed 0 of 20 against raw's 6 of 20 on the
          ;; same setpoint and seeds (sign test p=0.031) while spending 2.4x the
          ;; input tokens. The default is a measurement now; changing it back
          ;; should mean new numbers, not a new opinion.
          (is (= false (:kg-compress cfg)))
          (is (= "raw" (:context-strategy cfg))))))))

(deftest env-overrides-defaults
  (let [env {"AGENT_DEFAULT_MODEL""anthropic/claude-sonnet"
             "AGENT_MAX_TURNS" "100"
             "AGENT_KG_COMPRESS" "false"
             "AGENT_TOKEN_BUDGET" "4000"
             "AGENT_PRESET" "researcher"}
        result (config/resolve-AgentLoopConfig {} {:env-fn #(get env %)})]
    (is (r/ok? result))
    (when (r/ok? result)
      (let [cfg (:ok result)]
        (is (= "anthropic/claude-sonnet" (:model cfg)))
        (is (= 100 (:max-turns cfg)))
        (is (= false (:kg-compress cfg)))
        (is (= 4000 (:token-budget cfg)))
        (is (= "researcher" (:preset cfg)))))))

(deftest explicit-overrides-win
  (let [result (config/resolve-AgentLoopConfig
                 {:model "custom/model" :max-turns 50}
                 {:env-fn (constantly nil)})]
    (is (r/ok? result))
    (when (r/ok? result)
      (let [cfg (:ok result)]
        (is (= "custom/model" (:model cfg)))
        (is (= 50 (:max-turns cfg)))))))

;; =============================================================================
;; Transcript backend resolution
;;
;; The whole transcript-backend switch rests on ONE config.edn key path, and
;; nothing tested it end to end. Two neighbouring paths look equally plausible
;; and are silent no-ops, so the exact path is pinned here: a rename that keeps
;; the code compiling would otherwise revert the backend without a failure.
;; =============================================================================

(defn- with-config
  "Run `f` with hive-mcp's config reading from the literal map `m`."
  [m f]
  (let [static-source (requiring-resolve 'hive-mcp.config.source/static-source)
        src-var       (requiring-resolve 'hive-mcp.config.core/*config-source*)]
    (with-redefs-fn {src-var (static-source m)} f)))

(deftest transcript-backend-resolution-order
  (testing "the config.edn key wins over the caller-supplied default"
    (with-config {:services {:agent {:transcript-backend :datalevin}}}
      #(is (= :datalevin (config/resolve-transcript-backend :datahike)))))

  (testing "a string value resolves the same as a keyword"
    (with-config {:services {:agent {:transcript-backend "datalevin"}}}
      #(is (= :datalevin (config/resolve-transcript-backend :datahike)))))

  (testing "the caller default applies when the key is absent"
    (with-config {:services {:agent {}}}
      #(is (= :datahike (config/resolve-transcript-backend :datahike)))))

  (testing "split is reachable through the same key"
    (with-config {:services {:agent {:transcript-backend :split-qdrant-datalevin}}}
      #(is (= :split-qdrant-datalevin (config/resolve-transcript-backend :datalevin))))))

(deftest transcript-backend-key-path-is-exact
  (testing "a top-level :transcript-store-backend is NOT read"
    ;; The override-map key name differs from the config.edn leaf name; writing
    ;; the override name into config.edn is the likely mis-edit and must not
    ;; appear to work.
    (with-config {:transcript-store-backend :datalevin}
      #(is (= :datahike (config/resolve-transcript-backend :datahike)))))

  (testing "[:services :agent :transcript-store-backend] is NOT read either"
    (with-config {:services {:agent {:transcript-store-backend :datalevin}}}
      #(is (= :datahike (config/resolve-transcript-backend :datahike))))))

(deftest transcript-store-default-is-datalevin
  (testing "the 1-arity caller default is Datalevin, not Datahike"
    (with-config {:services {:agent {}}}
      #(is (= :datalevin (config/resolve-transcript-backend nil))
           "resolve-transcript-store's 1-arity passes :datalevin"))))

(deftest run-agent-documents-the-resolved-kg-compress-default
  ;; fe61125 flipped the default to false and the run-agent docstring kept
  ;; saying "default: true" for three weeks. The doc is pinned to the value
  ;; resolution actually returns, so the next flip has to update both.
  (let [cfg      (:ok (config/resolve-AgentLoopConfig {} {:env-fn (constantly nil)}))
        doc      (:doc (meta #'loop-core/run-agent))
        kg-line  (some #(when (re-find #":kg-compress\?" %) %)
                       (str/split-lines doc))]
    (is (some? kg-line) "run-agent documents :kg-compress?")
    (is (str/includes? kg-line (str "default: " (:kg-compress cfg)))
        (str "documented default must be the resolved one: " kg-line))
    (is (str/includes? doc ":context-strategy")
        "run-agent documents :context-strategy, which outranks :kg-compress?")))
