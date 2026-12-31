(ns hive-agent.run-tools.scope
  "Which hive tool calls a sandboxed subscription run may make: a named
   scope resolved to an allowlist of (tool, command) pairs. DEFAULT DENY: a
   tool the scope does not name, a command it does not allow, and a command
   it has never classified are all refused.

   A scope is DATA, registered with `defmethod scope`. Adding a scope is
   adding a registration; nothing here or in the endpoint changes.

     {:scope/id     :hive-tools/read-only
      :scope/tools  {\"memory\" {:allow #{\"search\" ..} :deny #{\"add\" ..}} ..}
      :scope/guards {[\"web\" \"fetch\"] [{:guard :public-url :arg :url :required? true}]}}

   :allow is what the run may call. :deny is the CLASSIFICATION of every other
   verb the tool exposes today; it is never consulted to admit a call, only by
   the test that fails when a tool gains a verb the scope has not classified
   (`unclassified`). Hive tools are supertools dispatched on `command`, so the
   allowlist is per command, never per tool.

   :scope/guards are argument policies (hive-agent.run-tools.guards) a call
   must ALSO pass: a command being allowed admits its verb, not every argument
   it could carry."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-agent.tools.call-args :as call-args]))

;; ---------------------------------------------------------------------------
;; Contracts

(def ScopeId :qualified-keyword)

(def GuardSpec
  "One argument policy: GUARD (a hive-agent.run-tools.guards/check method)
   applied to every argument named in ARGS that the call carries. REQUIRED?
   refuses a call that carries none of them."
  [:map [:guard :keyword] [:args [:vector :keyword]] [:required? {:optional true} :boolean]])

(def ToolClass
  [:map [:allow [:set :string]] [:deny {:optional true} [:set :string]]])

(def Scope
  [:map
   [:scope/id ScopeId]
   [:scope/tools [:map-of :string ToolClass]]
   [:scope/guards {:optional true} [:map-of [:tuple :string :string] [:vector GuardSpec]]]
   [:scope/handlers {:optional true} [:map-of [:tuple :string :string] :keyword]]])

(def Refusal
  [:map [:error :keyword] [:tool :string] [:command [:maybe :string]] [:message :string]])

;; ---------------------------------------------------------------------------
;; Registry

(defmulti scope
  "The Scope registered under ID. Extend with defmethod; an unknown id is
   refused, never widened to a default."
  identity)

(defmethod scope :default [id]
  (throw (ex-info "Unknown hive-tools scope." {:error :run-tools/unknown-scope :scope id})))

(defn registered
  "Every scope id that currently has a registration."
  []
  (disj (set (keys (methods scope))) :default))

(defn registered?
  [id]
  (contains? (registered) id))

(def default-scope
  "The scope a subscription run gets when its provider names none."
  :hive-tools/read-only)

(defn resolve-scope
  "The Scope declared by a provider's PATHS (:hive-tools, defaulting to
   `default-scope` when absent). Refuses nil or an unregistered id."
  [paths]
  (scope (if (contains? paths :hive-tools) (:hive-tools paths) default-scope)))

(defmethod scope :hive-tools/none [_]
  {:scope/id :hive-tools/none :scope/tools {}})

;; ---------------------------------------------------------------------------
;; The read-only scope

(def ^:private carto-read
  "carto verbs that read the index or a source file and change nothing."
  #{"help" "describe" "status" "stale" "history" "ns" "fn" "impact" "schema" "types"
    "read-file" "read-form" "ask" "q" "datalog" "semantic-grep"
    "structural-grep" "structural-search" "ns-dag" "patterns-list" "patterns-run"
    "recipe-list" "carto_search" "carto_multi_search" "carto_definition"
    "carto_callers" "carto_callees" "carto_refs" "carto_implements"
    "carto_implementers" "carto_cut_edges" "carto_detect_list" "carto_detect"
    "carto_coverage" "contract-density" "fixture-list" "worktree-list" "guard-status"
    "action_head" "action_log" "suggest-extraction" "try-finally-scan"
    "carto-editing-status" "refactor-queue"})

(def ^:private carto-write
  "carto verbs that index, edit, plan an edit, execute code or hold state.
   `understand` invokes the function it explains when given a sample."
  #{"action_checkout" "action_commit" "action_plan" "action_redo_branches" "action_redo_to"
    "action_undo" "auto" "cancel" "candidate-preview" "carto_move_forms" "carto_transform"
    "carto_update_callers_requires" "carto_verify_emit-types" "carto_verify_isomorphism"
    "coll-insert" "create-file" "delete-comment" "delete-file" "delete-form" "edn-edit"
    "ensure-require" "extract-helper" "extract-namespace" "find-replace" "fixture-close"
    "fixture-drift" "fixture-open" "fixture-reset" "formula" "guard-release" "insert-form"
    "kg-rewrite-paths" "mallify" "move-namespace" "multi" "mutants" "ns-edit"
    "prune-requires" "raw-splice" "recipe" "refactor-tx" "relocate-plan" "rename-symbol"
    "reset-scope" "rewrite" "run-tests" "scaffold-test" "scan" "scan-polyglot"
    "speculate-branches" "sync" "tidy" "understand" "worktree-enter" "worktree-leave" "worktree-reap"
    "write-form"})

(def ^:private memory-read
  "memory and memory-kg verbs that read. `review` lists AND resolves, `reconcile`
   reports AND purges: both are classified as writes."
  #{"help" "search" "get" "query" "batch-get" "metadata" "expiring"
    "kg traverse" "kg batch-traverse" "kg context" "kg impact" "kg path" "kg stats"
    "kg subgraph" "plan get" "plan list" "plan search" "plan status"})

(def ^:private memory-write
  #{"add" "artifact list" "artifact reap" "artifact register" "artifact verify" "batch"
    "batch-add" "batch-demote" "batch-duration" "batch-edit" "batch-feedback"
    "batch-promote" "batch-reembed" "batch-tags" "cleanup" "decay" "demote" "duration"
    "edit" "enclave" "enclave help" "enclave init" "enclave off" "enclave on"
    "enclave repair" "enclave seal-project" "enclave seal-project-status" "enclave status"
    "enclave vault-grant" "enclave vault-revoke" "enclave vault-status" "enclave-init"
    "enclave-off" "enclave-on" "enclave-status" "expire" "feedback" "finding"
    "finding-list" "finding-resolve" "friction" "friction-hypothesize" "friction-list"
    "friction-resolve" "friction-review" "helpfulness" "import" "ingest batch"
    "ingest budget" "ingest cancel" "ingest connect" "ingest corpus-classify"
    "ingest corpus-file" "ingest corpus-refile" "ingest corpus-taxonomy" "ingest coverage"
    "ingest cross-connect" "ingest figures" "ingest file" "ingest help" "ingest ingest-full"
    "ingest ingest-full-batch" "ingest man" "ingest man-pages" "ingest offload"
    "ingest parallel" "ingest search" "ingest source" "ingest sources" "ingest status"
    "ingest synthesize" "ingest synthesize-batch" "ingest tldr" "ingest web"
    "ingest worker" "keyring-sandbox" "keyring-sandbox-drop" "kg batch-edge"
    "kg cleanup-synthetics" "kg edge" "kg promote" "kg prune-derived-excess" "kg reground"
    "kg remove-edge" "log_access" "migrate" "migrate-scoped" "migration adapters"
    "migration backup" "migration export" "migration import" "migration list"
    "migration restore" "migration status" "migration switch" "migration sync"
    "migration validate" "plan archive" "plan update" "promote" "reconcile" "reembed"
    "rekey" "relocate-reset-cursor" "relocate-start" "relocate-status" "relocate-stop"
    "rename" "review" "seal" "seal-edges" "seal-mode" "seal-status" "sealed-edges" "tags"
    "unseal" "unseal-edges" "work-handoff-accept" "work-handoff-challenge"
    "work-handoff-grant" "work-handoff-init" "work-handoff-push" "work-handoff-revoke"
    "work-handoff-revoke-accept" "work-handoff-serve" "work-init" "work-install"
    "work-lock" "work-seal-existing" "work-uninstall" "work-unlock" "workspace abandon"
    "workspace activate" "workspace delta" "workspace get" "workspace help"
    "workspace put" "workspace settle" "xpoll"})

(def ^:private kg-read
  "Knowledge-graph verbs that read and change nothing. `embeddings` (op compute),
   `community-recompute`, `consistency-check`, `synth-run` and the vcs verbs that
   move a branch are writes."
  #{"help" "batch-traverse" "bridges" "cluster" "community" "community-list" "connect"
    "consistency-list" "context" "datalog" "deep-explore" "diff" "digest" "expand"
    "explain" "explore" "focus" "frontier" "gaps-list" "impact" "impact-weighted"
    "link-predict" "merge-candidates" "neighborhood" "neighbors" "orient" "outline"
    "path" "rank" "ranked-traverse" "recall" "relate" "stats" "subgraph"
    "subgraph-semantic" "suggest-branch" "summarize" "topic" "traverse" "vcs-branches"
    "vcs-history" "vcs-status"})

(def ^:private kg-write
  #{"batch-edge" "cleanup-synthetics" "community-recompute" "consistency-check" "edge"
    "embeddings" "promote" "reground" "remove-edge" "synth-run" "vcs-branch"
    "vcs-checkout" "vcs-merge" "vcs-snapshot"})

(def ^:private code-carto-read
  "The `code` tool's carto group: every read verb of `carto` prefixed with
   `carto `, plus the short aliases `code carto` accepts."
  (into #{"carto search" "carto multi-search" "carto definition" "carto callers"
          "carto callees" "carto refs"}
        (map #(str "carto " %))
        carto-read))

(def ^:private code-write
  "Non-read `code` verbs and every mutating `carto` verb under `code`."
  (into #{"help" "analysis" "arch-eco-emit" "arch-list" "arch-persona" "arch-render"
          "arch-snapshot" "carto" "cider" "cljs" "clojure" "clojure check"
          "clojure repair" "clojure format" "clojure eval" "clojure wrap"
          "elm" "flow" "flow status" "flow walk"}
        (map #(str "carto " %))
        carto-write))

(def ^:private project-write
  "All `project` verbs outside the read-only kanban/catchup allowlist."
  #{"help" "config get" "config list" "config path" "config reload" "config set"
    "config validate" "files" "find" "guard permission" "guard waiver" "info"
    "kanban batch-create" "kanban batch-delete" "kanban batch-retag" "kanban batch-update"
    "kanban create" "kanban delete" "kanban diff" "kanban evolution" "kanban history"
    "kanban move" "kanban my-tasks" "kanban plan-schema" "kanban plan-to-kanban"
    "kanban restore" "kanban retag" "kanban roadmap" "kanban status" "kanban sync"
    "kanban timeline" "kanban update" "list" "metrics hotspots" "metrics reset"
    "metrics resources" "metrics snapshot" "migrate-kanban init" "migrate-kanban reset"
    "migrate-kanban run" "migrate-kanban status" "migrate-kanban step" "recent" "resume"
    "scan" "search" "session catchup" "session complete" "session context-evict"
    "session context-get" "session context-put" "session context-query"
    "session context-reconstruct" "session context-stats" "session history"
    "session whoami" "session wrap" "staleness" "transcript" "tree" "workflow complete"
    "workflow forge" "workflow forge multi-front" "workflow forge multi-front start"
    "workflow forge multi-front status" "workflow forge multi-front stop"
    "workflow forge quench" "workflow forge status" "workflow forge strike"
    "workflow forge strike-imperative" "workflow forge survey" "workflow goal-schema"
    "workflow ir" "workflow ir author" "workflow ir cancel" "workflow ir describe"
    "workflow ir get" "workflow ir list" "workflow ir method" "workflow ir register"
    "workflow ir run" "workflow ir status" "workflow ir vocabulary" "workflow plan-goal"
    "workflow wrap"})

(def ^:private path-args
  "Every argument a carto verb reads a host path from."
  [:file :path :paths :files :directory :dir :target-file])

(def ^:private workspace-file
  [{:guard :workspace-path :args [:file] :required? true}])

(def ^:private optional-workspace-dir
  [{:guard :workspace-path :args [:directory]}])

(def ^:private any-workspace-path
  "Every path argument, wherever it appears, stays in the workspace; a carto
   `scope` given as a path too (a project id passes)."
  [{:guard :workspace-path :args path-args}
   {:guard :workspace-scope :args [:scope :scopes]}])

(defmethod scope :hive-tools/read-only [_]
  {:scope/id :hive-tools/read-only
   :scope/tools
   {"carto"   {:allow carto-read :deny carto-write}
    "code"    {:allow code-carto-read :deny code-write}
    "memory"  {:allow memory-read :deny memory-write}
    "kg"      {:allow kg-read :deny kg-write}
    "project" {:allow #{"kanban get" "kanban list" "workflow catchup"}
               :deny project-write}
    "web"     {:allow #{"search" "fetch"}
               :deny #{"help" "crawl" "crawl-cancel" "crawl-status" "map" "scrape"}}}
   :scope/guards
   ;; A file read runs on the HOST, outside the sandbox: confined to the run's
   ;; workspace after symlink resolution. A fetch runs on the HOST: public
   ;; addresses only.
   ;; A [tool "*"] entry applies to every command of the tool.
   {["carto" "*"]               any-workspace-path
    ["code" "*"]                any-workspace-path
    ["memory" "*"]              optional-workspace-dir
    ["project" "*"]             optional-workspace-dir
    ["carto" "read-file"]       workspace-file
    ["code" "carto read-file"]  workspace-file
    ["web" "fetch"]             [{:guard :public-url :args [:url] :required? true}]}
   ;; The host fetcher may follow a redirect it never re-checks, so the fetch
   ;; runs here, re-checking every hop (hive-agent.run-tools.handlers).
   :scope/handlers
   {["web" "fetch"] :public-fetch}})

;; ---------------------------------------------------------------------------
;; Decisions (pure)

(defn command-of
  "The `command` of tool-call ARGS as a string, or nil."
  [args]
  (let [c (when (map? args) (get args :command))]
    (cond (string? c) c (keyword? c) (name c) :else nil)))

(defn allowed?
  "True when SCOPE allows TOOL with COMMAND. A nil command never matches."
  [scope tool command]
  (boolean (and (string? command)
                (contains? (get-in scope [:scope/tools tool :allow]) command))))

(defn refusal
  "The Refusal for TOOL/COMMAND under SCOPE, or nil when the verb is allowed."
  [scope tool command]
  (when-not (allowed? scope tool command)
    (let [known? (contains? (:scope/tools scope) tool)]
      {:error   (if known? :run-tools/command-denied :run-tools/tool-denied)
       :tool    tool
       :command command
       :message (str "Refused by run scope " (:scope/id scope) ": "
                     (if known?
                       (str tool " " (or command "<no command>") " is not a granted command")
                       (str tool " is not a granted tool"))
                     ".")})))

(defn guards
  "The argument guards SCOPE attaches to TOOL/COMMAND: the tool-wide
   [tool \"*\"] entry, then the command's own ([] when none)."
  [scope tool command]
  (into (get-in scope [:scope/guards [tool "*"]] [])
        (get-in scope [:scope/guards [tool command]] [])))

(defn handler
  "The local handler key SCOPE names for TOOL/COMMAND, or nil: the call then
   goes to the host dispatcher."
  [scope tool command]
  (get-in scope [:scope/handlers [tool command]]))

(defn granted-tools
  "tool name -> sorted vector of allowed commands, for every tool SCOPE names
   with at least one allowed command."
  [scope]
  (into (sorted-map)
        (keep (fn [[tool {:keys [allow]}]] (when (seq allow) [tool (vec (sort allow))])))
        (:scope/tools scope)))

(defn unclassified
  "SURFACE (tool -> set of verbs the tool exposes) restricted to the tools
   SCOPE names: tool -> the verbs SCOPE neither allows nor denies. {} when
   every verb is classified."
  [scope surface]
  (into (sorted-map)
        (keep (fn [[tool {:keys [allow deny]}]]
                (let [missing (remove #(or (contains? allow %) (contains? deny %))
                                      (get surface tool))]
                  (when (seq missing) [tool (vec (sort missing))]))))
        (:scope/tools scope)))

(defn normalized-args
  "ARGS with a compact schema's `extra_params` merged in, the way the
   dispatcher flattens them, so the guards judge exactly what will run. A key
   given both at the top level and in extra_params with different values is
   ambiguous and answers nil. An `extra_params` LEFT after that one unwrap is
   nested and answers nil too: never judge one command here and run another.
   The flattening lives in hive-agent.tools.call-args, shared with the bridge."
  [args]
  (call-args/flatten args))

(defn describe-scope
  "One line naming SCOPE's grants, for a tool description or a log line."
  [scope]
  (str (:scope/id scope) ": "
       (str/join "; " (map (fn [[t cs]] (str t " " (str/join "|" cs))) (granted-tools scope)))))

(m/=> registered [:=> [:cat] [:set :keyword]])
(m/=> registered? [:=> [:cat :any] :boolean])
(m/=> resolve-scope [:=> [:cat :map] Scope])
(m/=> command-of [:=> [:cat :any] [:maybe :string]])
(m/=> allowed? [:=> [:cat Scope :string [:maybe :string]] :boolean])
(m/=> refusal [:=> [:cat Scope :string [:maybe :string]] [:maybe Refusal]])
(m/=> guards [:=> [:cat Scope :string [:maybe :string]] [:vector GuardSpec]])
(m/=> handler [:=> [:cat Scope :string [:maybe :string]] [:maybe :keyword]])
(m/=> granted-tools [:=> [:cat Scope] [:map-of :string [:vector :string]]])
(m/=> unclassified [:=> [:cat Scope [:map-of :string [:set :string]]]
                    [:map-of :string [:vector :string]]])
(m/=> normalized-args [:=> [:cat :any] [:maybe :map]])
(m/=> describe-scope [:=> [:cat Scope] :string])
