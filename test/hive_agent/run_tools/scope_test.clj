(ns hive-agent.run-tools.scope-test
  "Unit and contract tests for hive-agent.run-tools.scope: default deny,
   command allowlist/denylist, extra_params normalization, unclassified-verb
   detection, open extensibility, and 100% malli contract coverage across
   every run-tools namespace."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.run-tools.attach]
            [hive-agent.run-tools.dispatch]
            [hive-agent.run-tools.endpoint]
            [hive-agent.run-tools.guards]
            [hive-agent.run-tools.handlers]
            [hive-agent.run-tools.scope :as scope]
            [hive-agent.run-tools.token]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [malli.core :as m]))

;; Live verb catalog snapshotted from hive-mcp tool help (2026-12-11).
;; When any tool gains a new verb, add it here and classify it in scope.clj.
(def ^:private known-surface
  {"carto"
   #{"action_checkout" "action_commit" "action_head" "action_log" "action_plan"
     "action_redo_branches" "action_redo_to" "action_undo" "ask" "auto" "cancel"
     "candidate-preview" "carto-editing-status" "carto_callees" "carto_callers"
     "carto_coverage" "carto_cut_edges" "carto_definition" "carto_detect"
     "carto_detect_list" "carto_implementers" "carto_implements" "carto_move_forms"
     "carto_multi_search" "carto_refs" "carto_search" "carto_transform"
     "carto_update_callers_requires" "carto_verify_emit-types" "carto_verify_isomorphism"
     "coll-insert" "contract-density" "create-file" "datalog" "delete-comment"
     "delete-file" "delete-form" "describe" "edn-edit" "ensure-require"
     "extract-helper" "extract-namespace" "find-replace" "fixture-close"
     "fixture-drift" "fixture-list" "fixture-open" "fixture-reset" "fn" "formula"
     "guard-release" "guard-status" "help" "history" "impact" "insert-form"
     "kg-rewrite-paths" "mallify" "move-namespace" "multi" "mutants" "ns" "ns-dag"
     "ns-edit" "patterns-list" "patterns-run" "prune-requires" "q" "raw-splice"
     "read-file" "read-form" "recipe" "recipe-list" "refactor-queue" "refactor-tx"
     "relocate-plan" "rename-symbol" "reset-scope" "rewrite" "run-tests"
     "scaffold-test" "scan" "scan-polyglot" "schema" "semantic-grep"
     "speculate-branches" "stale" "status" "structural-grep" "structural-search"
     "suggest-extraction" "sync" "tidy" "try-finally-scan" "types" "understand"
     "worktree-enter" "worktree-leave" "worktree-list" "worktree-reap" "write-form"}
   "code"
   #{"analysis" "arch-eco-emit" "arch-list" "arch-persona" "arch-render"
     "arch-snapshot" "carto" "carto search" "carto multi-search" "carto definition"
     "carto callers" "carto callees" "carto refs" "carto read-file" "carto read-form"
     "carto history" "carto describe" "carto carto_search" "carto write-form"
     "carto find-replace" "carto delete-file" "cider" "cljs" "clojure"
     "clojure check" "clojure repair" "clojure format" "clojure eval" "clojure wrap"
     "elm" "flow" "flow status" "flow walk" "help"}
   "memory"
   #{"add" "artifact list" "artifact reap" "artifact register" "artifact verify"
     "batch" "batch-add" "batch-demote" "batch-duration" "batch-edit" "batch-feedback"
     "batch-get" "batch-promote" "batch-reembed" "batch-tags" "cleanup" "decay" "demote"
     "duration" "edit" "enclave" "enclave help" "enclave init" "enclave off" "enclave on"
     "enclave repair" "enclave seal-project" "enclave seal-project-status" "enclave status"
     "enclave vault-grant" "enclave vault-revoke" "enclave vault-status" "enclave-init"
     "enclave-off" "enclave-on" "enclave-status" "expire" "expiring" "feedback" "finding"
     "finding-list" "finding-resolve" "friction" "friction-hypothesize" "friction-list"
     "friction-resolve" "friction-review" "get" "help" "helpfulness" "import" "ingest batch"
     "ingest budget" "ingest cancel" "ingest connect" "ingest corpus-classify"
     "ingest corpus-file" "ingest corpus-refile" "ingest corpus-taxonomy" "ingest coverage"
     "ingest cross-connect" "ingest figures" "ingest file" "ingest help" "ingest ingest-full"
     "ingest ingest-full-batch" "ingest man" "ingest man-pages" "ingest offload"
     "ingest parallel" "ingest search" "ingest source" "ingest sources" "ingest status"
     "ingest synthesize" "ingest synthesize-batch" "ingest tldr" "ingest web" "ingest worker"
     "keyring-sandbox" "keyring-sandbox-drop" "kg batch-edge" "kg batch-traverse"
     "kg cleanup-synthetics" "kg context" "kg edge" "kg impact" "kg path" "kg promote"
     "kg prune-derived-excess" "kg reground" "kg remove-edge" "kg stats" "kg subgraph"
     "kg traverse" "log_access" "metadata" "migrate" "migrate-scoped" "migration adapters"
     "migration backup" "migration export" "migration import" "migration list"
     "migration restore" "migration status" "migration switch" "migration sync"
     "migration validate" "plan archive" "plan get" "plan list" "plan search" "plan status"
     "plan update" "promote" "query" "reconcile" "reembed" "rekey" "relocate-reset-cursor"
     "relocate-start" "relocate-status" "relocate-stop" "rename" "review" "seal"
     "seal-edges" "seal-mode" "seal-status" "sealed-edges" "search" "tags" "unseal"
     "unseal-edges" "work-handoff-accept" "work-handoff-challenge" "work-handoff-grant"
     "work-handoff-init" "work-handoff-push" "work-handoff-revoke"
     "work-handoff-revoke-accept" "work-handoff-serve" "work-init" "work-install"
     "work-lock" "work-seal-existing" "work-uninstall" "work-unlock" "workspace abandon"
     "workspace activate" "workspace delta" "workspace get" "workspace help" "workspace put"
     "workspace settle" "xpoll"}
   "kg"
   #{"batch-edge" "batch-traverse" "bridges" "cleanup-synthetics" "cluster" "community"
     "community-list" "community-recompute" "connect" "consistency-check"
     "consistency-list" "context" "datalog" "deep-explore" "diff" "digest" "edge"
     "embeddings" "expand" "explain" "explore" "focus" "frontier" "gaps-list" "help" "impact"
     "impact-weighted" "link-predict" "merge-candidates" "neighborhood" "neighbors"
     "orient" "outline" "path" "promote" "rank" "ranked-traverse" "recall" "reground"
     "relate" "remove-edge" "stats" "subgraph" "subgraph-semantic" "suggest-branch"
     "summarize" "synth-run" "topic" "traverse" "vcs-branch" "vcs-branches"
     "vcs-checkout" "vcs-history" "vcs-merge" "vcs-snapshot" "vcs-status"}
   "project"
   #{"config get" "config list" "config path" "config reload" "config set" "config validate"
     "files" "find" "guard permission" "guard waiver" "help" "info" "kanban batch-create"
     "kanban batch-delete" "kanban batch-retag" "kanban batch-update" "kanban create"
     "kanban delete" "kanban diff" "kanban evolution" "kanban get" "kanban history"
     "kanban list" "kanban move" "kanban my-tasks" "kanban plan-schema"
     "kanban plan-to-kanban" "kanban restore" "kanban retag" "kanban roadmap" "kanban status"
     "kanban sync" "kanban timeline" "kanban update" "list" "metrics hotspots" "metrics reset"
     "metrics resources" "metrics snapshot" "migrate-kanban init" "migrate-kanban reset"
     "migrate-kanban run" "migrate-kanban status" "migrate-kanban step" "recent" "resume"
     "scan" "search" "session catchup" "session complete" "session context-evict"
     "session context-get" "session context-put" "session context-query"
     "session context-reconstruct" "session context-stats" "session history"
     "session whoami" "session wrap" "staleness" "transcript" "tree" "workflow catchup"
     "workflow complete" "workflow forge" "workflow forge multi-front"
     "workflow forge multi-front start" "workflow forge multi-front status"
     "workflow forge multi-front stop" "workflow forge quench" "workflow forge status"
     "workflow forge strike" "workflow forge strike-imperative" "workflow forge survey"
     "workflow goal-schema" "workflow ir" "workflow ir author" "workflow ir cancel"
     "workflow ir describe" "workflow ir get" "workflow ir list" "workflow ir method"
     "workflow ir register" "workflow ir run" "workflow ir status" "workflow ir vocabulary"
     "workflow plan-goal" "workflow wrap"}
   "web"
   #{"crawl" "crawl-cancel" "crawl-status" "fetch" "help" "map" "scrape" "search"}})

(deftest default-deny-and-read-only-allowlist
  (let [ro   (scope/scope :hive-tools/read-only)
        none (scope/scope :hive-tools/none)]
    (is (m/validate scope/Scope ro))
    (is (m/validate scope/Scope none))
    (is (= {} (scope/granted-tools none)))
    (testing "unlisted tools are denied"
      (doseq [tool ["bash" "clojure_eval" "fs" "git" "swarm" "cloak" "compose" "emacs" "hot" "multi"]]
        (is (false? (scope/allowed? ro tool "help")))
        (is (= :run-tools/tool-denied (:error (scope/refusal ro tool "help"))))))
    (testing "nil and unknown commands are denied"
      (is (= :run-tools/command-denied (:error (scope/refusal ro "memory" nil))))
      (is (= :run-tools/command-denied (:error (scope/refusal ro "memory" "invented-verb")))))
    (testing "every classified denied verb is refused"
      (doseq [[tool {:keys [allow deny]}] (:scope/tools ro)]
        (is (empty? (set/intersection allow deny)) (str tool " allow and deny must be disjoint"))
        (doseq [cmd deny]
          (is (false? (scope/allowed? ro tool cmd)) (str tool " " cmd " must be denied"))
          (is (= :run-tools/command-denied (:error (scope/refusal ro tool cmd)))))))
    (testing "read-only verbs are allowed"
      (doseq [[tool cmd] [["memory" "search"] ["memory" "get"] ["memory" "query"]
                          ["memory" "batch-get"] ["memory" "metadata"] ["memory" "kg traverse"]
                          ["memory" "kg context"] ["memory" "kg impact"] ["memory" "kg path"]
                          ["memory" "kg stats"] ["memory" "kg subgraph"] ["memory" "kg batch-traverse"]
                          ["code" "carto search"] ["code" "carto multi-search"]
                          ["code" "carto definition"] ["code" "carto callers"]
                          ["code" "carto callees"] ["code" "carto refs"]
                          ["code" "carto read-file"] ["code" "carto history"]
                          ["code" "carto describe"] ["code" "carto carto_search"]
                          ["code" "carto read-form"]
                          ["project" "kanban get"] ["project" "kanban list"]
                          ["project" "workflow catchup"]
                          ["web" "search"] ["web" "fetch"]]]
        (is (true? (scope/allowed? ro tool cmd)) (str tool " " cmd " must be allowed"))
        (is (nil? (scope/refusal ro tool cmd)))))
    (testing ":hive-tools/none denies everything"
      (is (= :run-tools/tool-denied (:error (scope/refusal none "memory" "search")))))))

(deftest unclassified-verbs-are-caught
  (let [ro (scope/scope :hive-tools/read-only)]
    (is (= {} (scope/unclassified ro known-surface))
        "every known verb of every granted tool must be explicitly classified")
    (is (= {"memory" ["surprise-write"] "web" ["new-verb"]}
           (scope/unclassified ro (-> known-surface
                                      (update "memory" conj "surprise-write")
                                      (update "web" conj "new-verb"))))
        "an unclassified verb fails loudly")))

(deftest resolve-scope-and-extensibility
  (is (= :hive-tools/read-only (:scope/id (scope/resolve-scope {}))))
  (is (= :hive-tools/none (:scope/id (scope/resolve-scope {:hive-tools :hive-tools/none}))))
  (doseq [bad [{:hive-tools nil} {:hive-tools :hive-tools/unknown} {:hive-tools "read-only"}]]
    (is (= :run-tools/unknown-scope
           (:error (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                         (scope/resolve-scope bad))))))))
  (testing "adding a scope is a defmethod addition, never an edit of scope.clj"
    (defmethod scope/scope ::test-custom [_]
      {:scope/id ::test-custom
       :scope/tools {"memory" {:allow #{"get"}}}})
    (try
      (is (scope/registered? ::test-custom))
      (is (true? (scope/allowed? (scope/scope ::test-custom) "memory" "get")))
      (is (false? (scope/allowed? (scope/scope ::test-custom) "memory" "search")))
      (finally
        (remove-method scope/scope ::test-custom)))))

(deftest normalized-args-flattens-extra-params-and-rejects-clashes
  (is (= {:command "search" :query "x"}
         (scope/normalized-args {:command "search" :extra_params {"query" "x"}})))
  (is (= {:command "search" :query "x"}
         (scope/normalized-args {"command" "search" "query" "x"})))
  (is (= {:command "search"}
         (scope/normalized-args {:command "search" :extra_params {:command "search"}})))
  (is (nil? (scope/normalized-args {:command "search" :extra_params {:command "add"}}))
      "a conflicting command in extra_params is refused as ambiguous")
  (testing "nested extra_params is refused, never left for a second unwrap"
    (is (nil? (scope/normalized-args
               {:command "search"
                :extra_params {:extra_params {:command "add"}}}))
        "nested command")
    (is (nil? (scope/normalized-args
               {:command "carto read-file"
                :file "/tmp/hive-workspace/a.clj"
                :extra_params {:extra_params {:file "/etc/passwd"}}}))
        "nested file")
    (is (nil? (scope/normalized-args
               {:command "fetch"
                :url "https://example.com"
                :extra_params {:extra_params {:url "http://127.0.0.1:7911/mcp"}}}))
        "nested url")
    (is (nil? (scope/normalized-args
               {:command "search"
                :extra_params {"extra_params" {"command" "add"}}}))
        "nested under a string key")))

(deftest call-args-flatten-is-the-one-helper-scope-and-bridge-share
  (require 'hive-agent.tools.call-args)
  (let [flatten (deref (requiring-resolve 'hive-agent.tools.call-args/flatten))]
    (is (fn? flatten))
    (is (= {:command "search" :query "x"}
           (flatten {:command "search" :extra_params {"query" "x"}})))
    (is (nil? (flatten {:command "search" :extra_params {:extra_params {:command "add"}}})))
    (let [required (set (map ns-name (vals (ns-aliases 'hive-agent.tools.call-args))))]
      (is (not (contains? required 'hive-agent.run-tools.scope))
          "the helper does not require the scope")
      (is (not (contains? required 'hive-agent.tools.bridge))
          "the helper does not require the bridge")))
  (testing "scope/normalized-args is that shared flatten, not a second copy"
    (is (= (scope/normalized-args {:command "search" :extra_params {:query "x"}})
           ((deref (requiring-resolve 'hive-agent.tools.call-args/flatten))
            {:command "search" :extra_params {:query "x"}})))))

(deftest-contract-coverage run-tools-contract-coverage
  {:paths  ["src/hive_agent/run_tools/scope.clj"
            "src/hive_agent/run_tools/guards.clj"
            "src/hive_agent/run_tools/dispatch.clj"
            "src/hive_agent/run_tools/handlers.clj"
            "src/hive_agent/run_tools/token.clj"
            "src/hive_agent/run_tools/endpoint.clj"
            "src/hive_agent/run_tools/attach.clj"
            "src/hive_agent/tools/call_args.clj"]
   :exempt {}})
