(ns hive-agent.tools.bridge
  "Bridge between OpenRouter tool_call format and tool execution.

   Two-tier dispatch:
   1. Native JVM tools (read_file, file_write, glob_files, grep, bash)
      — implemented directly, no external dependency
   2. hive-mcp tools (memory, agent, etc.)
      — delegated via requiring-resolve to hive-mcp executor

   ## ToolContext (v0.4 refactor)
   Previously we used `^:dynamic *cwd*` / `*agent-id*`. Dynamic bindings are
   lost across `(future ...)` / `pmap` unless wrapped in `bound-fn`, which
   makes parallel tool execution subtly broken.

   Now: every tool fn takes an explicit `ToolContext` record as its first
   argument. The ctx is constructed at the loop boundary and threaded through
   `execute-tool-calls` → `execute-tool-call` → handler. Thread-safe by
   construction — no binding required for pmap.

   ## Architecture
   OpenRouter sends tool_calls as:
     {:id \"call_123\"
      :function {:name \"read_file\" :arguments \"{\\\"path\\\": \\\"/tmp/x\\\"}\"}}

   We parse the JSON arguments, dispatch to the appropriate handler,
   and return the result in OpenRouter message format:
     {:role \"tool\" :tool_call_id \"call_123\" :content \"file contents\"}"
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [hive-agent.tools.schema :as tschema]
            [malli.core :as m]
            [hive-agent.sandbox.bwrap :as bwrap]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.sandboxed :as sandboxed]
            [hive-agent.tools.unknown-tool :as unknown-tool]
            [hive-agent.loop.park-owner :as park-owner]
            [hive-agent.swarm.spawn-intents :as intents]
            [taoensso.timbre :as log]
            [hive-agent.tools.eval-target :as eval-target]
            [hive-agent.tools.guard-gate :as guard-gate]
            [hive-agent.tools.grant-gate :as grant-gate]
            [hive-agent.tools.observation :as observation]
            [hive-agent.swarm.run-facts :as run-facts]
            [hive-agent.swarm.reap :as reap]
            [hive-agent.loop.worked-trees :as worked]
            [hive-agent.sandbox.registry :as registry]
            [hive-agent.sandbox.port :as sandbox-port]
            [hive-agent.compress.observations :as observations]
            [hive-agent.compress.arrival :as arrival]
            [hive-agent.tools.process-tree :as process-tree]
            [hive-agent.loop.stall-probe :as stall-probe]
            [hive-agent.tools.grep :as grep]
            [hive-agent.tools.result-cap :as result-cap]
            [hive-agent.swarm.owned-sessions :as owned-sessions]
            [hive-agent.swarm.owned-sessions-effect :as owned-sessions-effect]
            [hive-agent.tools.shell-scope :as shell-scope]
            [hive-agent.sixth-sense.lineage :as lineage]
            [hive-agent.tools.caller :as caller]
            [hive-agent.tools.call-trace :as call-trace]
            [hive-agent.tools.carto-tools :as carto-tools]
            [hive-agent.tools.warmup :as warmup]
            [hive-agent.loop.budget.plead :as plead]
            [hive-agent.loop.run-bounds :as run-bounds]
            [hive-agent.tools.call-args :as call-args])
  (:import [java.nio.file FileSystems Paths Files]
           [java.lang ProcessHandle]))

;; =============================================================================
;; ToolContext — immutable per-invocation context (replaces dynamic vars)
;; =============================================================================

;; sandbox is a resolved hive-agent.sandbox.policy/Policy or nil. When present,
;; native tools dispatch to hive-agent.tools.sandboxed through sandbox-runner
;; (an ISandbox), and cljw is the absolute cljw binary clojure_eval runs.
;; budget is the run's TurnBudget atom (hive-agent.loop.budget); the
;; request_turns tool extends it. Absent, that tool answers that this run has
;; no lease to extend.
(defrecord ToolContext [cwd agent-id ling-id project-id sandbox sandbox-runner cljw budget
                        eval-target eval-report])

(defn make-context
  "Construct a ToolContext. All fields optional (nil-safe). A :sandbox policy
   resolves its backend through `hive-agent.sandbox.registry` (default :bwrap);
   an unknown or unavailable backend refuses every tool call rather than
   falling back. An explicit :sandbox-runner is a test seam and wins.

   :eval-target is an IEvalTarget, a kind (:project-nrepl | :cljw |
   :coordinator) or nil, resolved by hive-agent.tools.eval-target/resolve-target:
   a sandbox forces :cljw, nil means the project nREPL for :cwd, and
   :coordinator is only ever the result of naming it. :eval-report is an
   optional (fn [ctx report]) audit sink for every clojure_eval. :lineage
   is the ling's park-owner lineage (hive-agent.loop.park-owner): a map, or
   a delay or 0-arg fn answering one (see `ctx-lineage`). :run-id
   associates native bash children with this run for reaping on exit, and
   owns a lifecycle backend: the context is rebuilt every turn, so the run's
   backend is constructed once and reused until the run ends."
  [{:keys [cwd agent-id ling-id project-id sandbox sandbox-runner cljw budget
           eval-target eval-report run-id allowed-tools disallowed-tools park lineage
           awaiter-lookup arrival-fn model provider parent live-children-fn]
    :as spawn-opts}]
  (let [runner (when sandbox
                 (or sandbox-runner (registry/run-backend run-id sandbox spawn-opts)))]
    (assoc (->ToolContext cwd agent-id ling-id project-id sandbox
                          runner
                          (when sandbox (or cljw (bwrap/which "cljw")))
                          budget
                          (eval-target/resolve-target eval-target (some? sandbox))
                          eval-report)
           :run-id run-id
           :park park
           :lineage lineage
           :awaiter-lookup awaiter-lookup
           :arrival-fn arrival-fn
           ;; The run's own model, provider and parent: an await create the
           ;; ling makes stamps them on its owner (park-owner/stamp-create-args).
           :model model
           :provider provider
           :parent parent
           :live-children-fn live-children-fn
           :allowed-tools allowed-tools
           :disallowed-tools disallowed-tools)))

(def warm-up-window-ms
  "How long after the host JVM starts a delegated call that times out in its
   handler is retried: addon init took 20 to 26 s and carto datalog p99 68 s
   right after a restart. HIVE_AGENT_
   WARM_UP_MS overrides it; 0 turns the retry off."
  (or (some-> (System/getenv "HIVE_AGENT_WARM_UP_MS") parse-long)
      300000))

(defn host-warming-up?
  "True while the host JVM is younger than warm-up-window-ms."
  []
  (< (.getUptime (java.lang.management.ManagementFactory/getRuntimeMXBean))
     (long warm-up-window-ms)))

(def ^:private warm-up-retries 3)

(defn handler-timeout?
  "True when a delegated call's RESULT failed on a HANDLER timeout (the host
   answered 'handler error ... timeout': its handler or an addon it waits on
   did not answer in time). A tool's own timeout (a bash command past its
   timeout_ms, a call past the bridge's wait) is not one: retrying it re-runs
   the work the caller bounded. Pure."
  [result]
  (let [error (str (when (map? result) (:error result)))]
    (and (map? result)
         (not (:success result))
         (boolean (re-find #"(?i)\bhandler error\b" error))
         (boolean (re-find #"(?i)\btime(d)?[ -]?out\b" error)))))

(defn- call-through-warm-up
  "Run the delegated call (CALL!) and, while the host is warming up (ctx's
   :warm-up? port, else host-warming-up?), retry a handler timeout up to
   warm-up-retries times after a growing backoff (2 s, 4 s, 8 s; ctx's
   :warm-up-sleep replaces the sleep). Any other answer, and every answer
   once the host is warm, is returned as it came."
  [ctx tool-name call!]
  (let [warm-up? (or (:warm-up? ctx) host-warming-up?)
        sleep!   (or (:warm-up-sleep ctx) #(Thread/sleep (long %)))]
    (loop [n 0]
      (let [result (call!)]
        (if (and (< n warm-up-retries) (handler-timeout? result) (warm-up?))
          (let [wait (* 2000 (bit-shift-left 1 n))]
            (log/warn "[bridge] handler timeout while the host warms up; retrying"
                      {:tool tool-name :agent-id (:agent-id ctx) :retry (inc n) :backoff-ms wait})
            (sleep! wait)
            (recur (inc n)))
          result)))))

(defn- confined-spawn-args!
  "FLAT-ARGS of a delegated call, a sandboxed ling's spawn confined so every
   child is sandboxed with a cwd inside the parent's root. Throws, refusing the call, when a child may not
   be."
  [ctx tool-name flat-args]
  (let [args (sandboxed/confine-spawn-args (:sandbox ctx) tool-name flat-args)]
    (when (:error args)
      (throw (ex-info (:error args) {:sandbox/spawn-refused true})))
    args))

(defn- flat-delegated-args
  "PARSED-ARGS of a delegated call, already flattened BEFORE the gates
   (`call-args/flatten` in `run-observed`), a sandboxed ling's spawn confined
   (confined-spawn-args!). No extra_params merge happens here: one unwrap, and
   it is before every gate."
  [ctx tool-name flat-args]
  (confined-spawn-args! ctx tool-name flat-args))

(defn- flatten-call-args
  "PARSED-ARGS flattened for the gates (hive-agent.tools.call-args/flatten):
   one level of `extra_params` merged, nil when nested or ambiguous."
  [parsed-args]
  (call-args/flatten parsed-args))

(def ^:private nested-extra-params-refusal
  "Error: refused: extra_params is nested or repeats an argument with another value; nothing ran")

(def ^ToolContext empty-context
  "Empty context: the fallback when no ctx is supplied (tests, REPL). It has
   no eval target, so clojure_eval under it is refused."
  (->ToolContext nil nil nil nil nil nil nil nil nil nil))

;; =============================================================================
;; Native Tool Implementations (JVM — no external deps)
;; =============================================================================
;; Each takes (ctx, args). ctx currently consumed only by bash for cwd default,
;; but signature is uniform so future tools can read project-id / agent-id.

(defn- native-read-file
  "Read a file's contents. Returns string content or error."
  [_ctx {:keys [path offset limit]}]
  (let [f (io/file path)]
    (if (.exists f)
      (if (.isDirectory f)
        {:error (str "Path is a directory: " path)}
        (let [lines (vec (line-seq (io/reader f)))
              start (or offset 0)
              end (if limit (min (+ start limit) (count lines)) (count lines))
              selected (subvec lines start end)]
          {:content (str/join "\n" selected)
           :lines (count selected)
           :total-lines (count lines)}))
      {:error (str "File not found: " path)})))

(defn- native-file-write
  "Write content to a file. Creates parent dirs if needed. A missing or
   empty content is refused, naming output-limit truncation
   (sandboxed/empty-content-refusal), and nothing is written."
  [_ctx {:keys [file_path content]}]
  (or (sandboxed/empty-content-refusal file_path content)
      (let [f (io/file file_path)]
        (.mkdirs (.getParentFile f))
        (spit f content)
        {:written true :path file_path :bytes (count content)})))

(defn- native-glob
  "Find files matching a glob pattern."
  [_ctx {:keys [pattern path]}]
  (let [root (or path ".")
        root-path (Paths/get root (into-array String []))
        matcher (.getPathMatcher (FileSystems/getDefault) (str "glob:" pattern))
        results (atom [])]
    (Files/walkFileTree root-path
                        (reify java.nio.file.FileVisitor
                          (preVisitDirectory [_ _dir _attrs] java.nio.file.FileVisitResult/CONTINUE)
                          (visitFile [_ file _attrs]
                            (let [rel (.relativize root-path file)]
                              (when (.matches matcher rel)
                                (swap! results conj (str file))))
                            java.nio.file.FileVisitResult/CONTINUE)
                          (visitFileFailed [_ _file _exc] java.nio.file.FileVisitResult/CONTINUE)
                          (postVisitDirectory [_ _dir _exc] java.nio.file.FileVisitResult/CONTINUE)))
    {:files (sort @results) :count (count @results)}))

(defn- native-grep
  "Search file contents with ripgrep; see hive-agent.tools.grep."
  [_ctx args]
  (grep/run-rg args))

(defn- destroy-tree!
  "Kill `proc` and every process it spawned."
  [^Process proc]
  (doseq [^ProcessHandle d (-> proc .toHandle .descendants .toList)]
    (.destroyForcibly d))
  (.destroyForcibly proc))

(def ^:private native-bash-default-timeout-ms
  "native-bash's deadline when the call names no timeout_ms."
  120000)

(defn- start-bash!
  "Start the shell at effective-dir with a private Git trace if available."
  ^Process [ctx argv effective-dir]
  (let [pb (ProcessBuilder. ^java.util.List (worked/shell-argv argv))]
    (when effective-dir (.directory pb (io/file effective-dir)))
    (.redirectErrorStream pb true)
    ;; The ling's id rides into the shell for the heavy-wait marker files.
    (when-let [a (some-> (:agent-id ctx) str not-empty)]
      (.put (.environment pb) "HIVE_AGENT_ID" a))
    (when-let [env (worked/shell-env)] (.putAll (.environment pb) env))
    (.redirectInput pb (java.lang.ProcessBuilder$Redirect/from (io/file "/dev/null")))
    (.start pb)))

(defn- run-bash
  "Run one already-started shell `proc` (the user's `command`) to its end or
   its `:timeout` ms. Samples JVM descendants every 100 ms for run-scoped
   reaping (see `native-bash`). While it lives the process is named to the
   run's stall probe (hive-agent.loop.stall-probe): a :tools stall reads its
   pid tree. A scoped launch registers the same pid as a plain one, because
   systemd-run --scope execs the command in place.

   `call` is {:command :timeout :timeout-ms}, where :timeout-ms is the value
   the caller named, kept only so a timeout can say whether the deadline was
   the tool's own default."
  [ctx ^Process proc {:keys [command timeout timeout-ms]}]
  (stall-probe/register-process! (:agent-id ctx) (.pid proc)
                                 {:tool "bash" :command (str command)})
  (let [output (future (slurp (.getInputStream proc)))
        record! (fn []
                  (when-let [run-id (:run-id ctx)]
                    (doseq [^ProcessHandle handle (process-tree/descendant-handles proc)]
                      (let [exe (some-> handle .info .command (.orElse nil))
                            start (some-> handle .info .startInstant (.orElse nil))]
                        (when (reap/jvm? {:exe exe})
                          (run-facts/record-child! run-id (.pid handle) start))))))]
    (try
      (loop [remaining (long timeout)]
        (record!)
        (let [slice (min remaining 100)
              finished? (.waitFor proc slice java.util.concurrent.TimeUnit/MILLISECONDS)]
          (cond
            finished? (do (record!) {:stdout (deref output 1000 "") :exit-code (.exitValue proc)})
            (<= remaining slice) (do (record!) (destroy-tree! proc)
                                     {:stdout (deref output 1000 "") :exit-code -1
                                      :error (str "Timed out: requested timeout " timeout " ms"
                                                  (when-not timeout-ms " (default; no timeout_ms given)")
                                                  ", elapsed " (+ (- timeout remaining) slice) " ms, started? true"
                                                  " (the command ran and was killed with its children)."
                                                  " Raise timeout_ms, or run it detached and poll"
                                                  " its output, then retry.")})
            :else (recur (- remaining slice)))))
      (finally
        (stall-probe/unregister-process! (:agent-id ctx) (.pid proc))
        ;; Leaving with the shell still alive means the wait was cut short
        ;; (the run thread interrupted by a kill or abort, or a throw): kill
        ;; the tree and stop the reader, or both outlive the run.
        (when (.isAlive proc)
          (destroy-tree! proc)
          (future-cancel output))))))

(defn- native-bash
  "Execute a bash command. Returns stdout, exit code and the :scope it ran in.
   Falls back to ctx's :cwd when no working_directory specified. Each command
   runs ONCE, in its own memory-limited systemd scope when a probe made before
   it said one can be made (hive-agent.tools.shell-scope/execute), so the
   kernel kills a runaway child at its limit and never the server; a memory
   kill answers :reason :shell/memory-limit. Otherwise it runs plain and
   :scope says why. Sample JVM descendants of this shell every 100 ms while it
   runs, recording their PID and birth instant for run-scoped reaping. A JVM
   the shell backgrounds and orphans is only attributable while it is still in
   the shell's tree, so the interval is the window that decides what reaping
   can see; the procfs walk keeps one sample under a millisecond."
  [ctx {:keys [command timeout_ms working_directory]}]
  (let [timeout (or timeout_ms native-bash-default-timeout-ms)
        effective-dir (or working_directory (:cwd ctx))
        call {:command command :timeout timeout :timeout-ms timeout_ms}
        launch (fn [argv] (run-bash ctx (start-bash! ctx argv effective-dir) call))]
    (shell-scope/execute command (shell-scope/default-ports launch))))

(defn- native-clojure-eval
  "Evaluate Clojure `code` through the ctx's IEvalTarget
   (hive-agent.tools.eval-target). The result names the target; a ctx with no
   target is refused. Multiple top-level forms are allowed. `port`, when
   given, names the nREPL for this call only."
  [ctx {:keys [code port]}]
  (eval-target/evaluate ctx code {:port port}))

(defn- native-request-turns
  "Ask for more turns or minutes on the run's budget, the ONE value the kernel
   reads its limits from, so a grant here is live on the very next turn. What
   the lease cannot give goes to the supervisor as a plea; borrow_from takes
   turns from a relative's lease instead. The answer text tells the model what
   it has now and what to expect."
  [ctx {:keys [turns minutes reason progress borrow_from]}]
  (if-let [budget* (:budget ctx)]
    (let [asked {:turns    (long (or turns 0))
                 :minutes  (long (or minutes 0))
                 :reason   (str reason)
                 :progress (str progress)}]
      {:content (if (str/blank? (str borrow_from))
                  (plead/ask-for-more! budget* asked)
                  (plead/borrow-from! budget* (assoc asked
                                                     :borrower (:agent-id ctx)
                                                     :lender   (str borrow_from))))})
    {:error "request_turns: this run has no turn budget to extend (no :budget on the tool context)"}))

(defn host-awaiter-lookup
  "The host's awaiter lookup fn (hive-mcp.await.registry/lookup-awaiter, arity 1,
   awaiter id -> awaiter map or nil), or nil when the host does not have it."
  []
  (try (requiring-resolve 'hive-mcp.await.registry/lookup-awaiter)
       (catch Throwable _ nil)))

(defn ctx-lineage
  "The park-owner lineage of the ling `ctx` belongs to: its :lineage (a
   map, or a delay or 0-arg fn answering one, so the chat-point walk runs
   only when a park or an await create needs it), else the lineage of its
   current ling id alone. A lineage source that throws falls back to the
   current id, never to nothing. Never throws."
  [ctx]
  (let [current (or (:ling-id ctx) (:agent-id ctx))
        src     (:lineage ctx)
        l       (try (cond (map? src)   src
                           (delay? src) @src
                           (fn? src)    (src)
                           :else        nil)
                     (catch Throwable t
                       (log/debug t "[bridge] lineage unavailable; using the ling id alone")
                       nil))]
    (if (map? l)
      (cond-> l
        (and current (nil? (:ling-id l))) (assoc :ling-id (str current))
        current (update :ling-ids (fnil conj #{}) (str current)))
      (park-owner/lineage current (:run-id ctx) nil))))

(defn awaiter-refusal
  "Why `awaiter-id` cannot be parked on by the ling `who`, or nil when it
   can. `who` is the ling's park-owner lineage (hive-agent.loop.park-owner:
   its current id, the ids and chat-point runs above it) or a bare ling id.
   Asks the host through `lookup` (awaiter id -> the awaiter map or nil),
   by default the soft-resolved var hive-mcp.await.registry/lookup-awaiter;
   a ctx :awaiter-lookup is that seam for the park tool. The awaiter must
   exist, be :pending and belong to this ling: its owner names the ling's
   current id, an earlier name in its lineage, or one of its runs
   (park-owner/owns?). A resumed ling therefore owns the awaiters it created
   before it was resumed. No lookup refuses: a park nobody can resume is
   never accepted."
  ([who awaiter-id] (awaiter-refusal (host-awaiter-lookup) who awaiter-id))
  ([lookup who awaiter-id]
   (if-not lookup
     "park: refused, the host has no await registry (hive-mcp.await.registry/lookup-awaiter), so nothing could resume this run. Continue working."
     (let [a (try (lookup awaiter-id) (catch Throwable _ ::failed))]
       (cond
         (= ::failed a)
         (str "park: refused, the await registry could not be read for " awaiter-id ". Continue working.")

         (nil? a)
         (str "park: refused, no awaiter " awaiter-id " exists. Create it with `swarm await create` first, then park with its id. Continue working.")

         (not= :pending (some-> (:status a) keyword))
         (str "park: refused, awaiter " awaiter-id " is " (pr-str (:status a)) ", not :pending. Continue working.")

         (not (park-owner/owns? who (:owner a)))
         (let [{:keys [ling-id]} (park-owner/as-lineage who)]
           (str "park: refused, awaiter " awaiter-id " belongs to another ling (owner ling_id "
                (pr-str (get-in a [:owner :ling-id])) ", you are " (pr-str ling-id)
                "). Create your own awaiter: `swarm await create` with ling_id " (pr-str ling-id)
                " (or omit ling_id). Continue working."))

         :else nil)))))

(def ^:private ended-statuses
  "Slave statuses that are no longer a live child."
  #{:killed :terminated :dead :completed :done :error :failed :stopped})

(defn host-live-children
  "The ids of the live children of agent `parent-id`, read from the host's
   swarm registry (hive-mcp.swarm.datascript/get-all-slaves, soft-resolved:
   its read already filters dead and stale rows), through the lineage
   normalizer the spawn gate uses. A row whose status says it ended is not
   live. FAIL-OPEN: an absent host or an unreadable registry answers #{},
   because refusing a park on a reader that blinked would stop work, and the
   old behaviour was to allow it. Never throws."
  [parent-id]
  (try
    (let [p (some-> parent-id str not-empty)]
      (if-let [read-rows (when p (requiring-resolve 'hive-mcp.swarm.datascript/get-all-slaves))]
        (let [rows    (remove #(contains? ended-statuses (some-> (:slave/status %) keyword)) (read-rows))
              parents (lineage/slave-parents rows)]
          (into (sorted-set) (keep (fn [[child par]] (when (= p par) child))) parents))
        #{}))
    (catch Throwable t
      (log/debug t "[bridge] live children unreadable; not refusing the park")
      #{})))

(defn- live-children-of
  "The live children of the run `ctx` belongs to: its :live-children-fn (the
   test seam, parent id -> ids), else the host registry read. Never throws."
  [ctx]
  (try ((or (:live-children-fn ctx) host-live-children) (:agent-id ctx))
       (catch Throwable t
         (log/debug t "[bridge] live children lookup failed; not refusing the park")
         #{})))

(defn- native-park
  "End this run on purpose to wait for an event. The awaiter is validated with
   the host first (`awaiter-refusal`); a refusal keeps the run alive and tells
   the ling why. On acceptance records the awaiter id on the run's park cell
   (the ctx :park atom the kernel reads after the turn); the kernel then ends
   the run :parked with no further LLM call, and the run resumes at its
   chat-point tip when the awaiter fires. A blank awaiter id, or a ctx without
   a park cell, is refused and the run goes on."
  [ctx {:keys [awaiter_id reason]}]
  (let [id (some-> awaiter_id str str/trim)]
    (cond
      (str/blank? id)
      {:error "park: awaiter_id is required (the id of the await this run waits on)"}

      (nil? (:park ctx))
      {:error "park: this run cannot be parked (no park cell on the tool context)"}

      :else
      (if-let [why (or (park-owner/children-refusal (live-children-of ctx))
                       (awaiter-refusal (or (:awaiter-lookup ctx) (host-awaiter-lookup))
                                        (ctx-lineage ctx) id))]
        {:error why}
        (do (reset! (:park ctx) (cond-> {:awaiter-id id}
                                  (not (str/blank? (str reason))) (assoc :reason (str reason))))
            {:content (str "Parked on awaiter " id ". This run ends now; do nothing further. "
                           "It resumes at this point when the awaiter fires"
                           (when-let [run-id (:run-id ctx)] (str " (run id " run-id ")"))
                           ".")})))))

;; =============================================================================
;; Native Tool Dispatch Table
;; =============================================================================

(def ^:private native-handlers
  "Tools implemented natively in the JVM, no external dependency.
   Each handler has signature (fn [ctx args] ...)."
  {"read_file"     native-read-file
   "file_write"    native-file-write
   "glob_files"    native-glob
   "grep"          native-grep
   "bash"          native-bash
   "clojure_eval"  native-clojure-eval
   "request_turns" native-request-turns
   "park"          native-park})

;; =============================================================================
;; hive-mcp Executor Delegation (for consolidated tools)
;; =============================================================================

(defonce ^:private resolved-handlers (atom {}))

(defn- resolve-handler!
  "Resolve a hive-mcp handler function by qualified symbol.
   Caches resolved vars for performance. Returns nil on failure."
  [qualified-sym]
  (or (get @resolved-handlers qualified-sym)
      (try
        (let [resolved (requiring-resolve qualified-sym)]
          (when resolved
            (swap! resolved-handlers assoc qualified-sym resolved)
            resolved))
        (catch Exception e
          (println (str "[bridge] Failed to resolve handler: " qualified-sym
                        " - " (.getMessage e)))
          nil))))

(defn clear-handler-cache!
  "Clear the resolved handler cache. Useful after hot-reload."
  []
  (reset! resolved-handlers {}))

(def native-descriptions
  "Prose for the native tier. `native-handlers` decides what actually
   dispatches; this map only labels it."
  {"read_file"     "Read file contents"
   "file_write"    "Write content to a file"
   "grep"          "Search file contents with ripgrep"
   "glob_files"    "Find files matching glob pattern"
   "bash"          "Execute bash command"
   "clojure_eval"  "Evaluate Clojure in this agent's eval target: its project's nREPL (default), cljw in its sandbox, or the coordinator JVM only when explicitly opted in"
   "request_turns" "Ask the turn-budget judge for more turns"
   "park"          "End this run to wait for an event; it resumes at this point"})

;; =============================================================================
;; Tool Registry (unified view)
;; =============================================================================

(defn tool-registry
  "Live map of dispatchable tool name -> {:description :tier}.

   Native entries are derived from `native-handlers` (what THIS JVM runs);
   delegated entries from the host catalog (what the executor runs). Because
   both halves are read from the things that do the dispatching, this cannot
   advertise a tool the bridge is unable to call — the failure mode it
   replaced was a hand-maintained copy that drifted from both.

   Native wins a name collision, matching `execute-tool-call`, which consults
   `native-handlers` before delegating."
  []
  (merge
   (into {}
         (map (fn [s] [(get-in s [:function :name])
                       {:description (get-in s [:function :description])
                        :tier        :delegated}]))
         (catalog/delegated-schemas))
   (into {}
         (map (fn [n] [n {:description (get native-descriptions n "Native JVM tool")
                          :tier        :native}]))
         (keys native-handlers))))

;; =============================================================================
;; Argument Parsing
;; =============================================================================

(defn- parse-arguments
  "Parse tool call arguments from JSON string to Clojure map.
   OpenRouter sends arguments as a JSON string.
   Returns empty map on parse failure (graceful degradation)."
  [arguments]
  (cond
    (map? arguments)    arguments
    (string? arguments) (if (str/blank? arguments)
                          {}
                          (try
                            (json/read-str arguments :key-fn keyword)
                            (catch Exception _e
                              {})))
    :else               {}))

;; =============================================================================
;; Result Formatting
;; =============================================================================

(defn- stdout-text
  "The text for a result's :stdout: the stream, or a marker when it was blank."
  [stdout]
  (if (str/blank? stdout) "(no output)" stdout))

(def ^:private result-renderers
  "Ordered [present? render] pairs that turn a tool result into the text the
   LLM sees: the FIRST whose `present?` holds on the result wins, and its
   `render` is applied to the result. Order is the contract — nil and a plain
   string are answered before any map shape, and the map keys are tried in
   their fixed priority. Adding a shape is a row here, not a new cond arm."
  [[nil?      (constantly "OK")]
   [string?   identity]
   [:error    #(str "Error: " (:error %))]
   [:content  :content]
   [:output   :output]
   [:stdout   #(stdout-text (:stdout %))]
   [:files    #(str/join "\n" (:files %))]
   [:text     :text]
   [map?      #(json/write-str %)]])

(defn- format-result
  "Format a tool result map as a string for the LLM.
   Handles various shapes: maps with :content, :error, :output, etc."
  [result]
  (if-let [render (some (fn [[present? render]]
                          (when (present? result) render))
                        result-renderers)]
    (render result)
    (str result)))

;; =============================================================================
;; Core Execution — Two-Tier Dispatch
;; =============================================================================

(defn- with-caller-context
  "Run F with hive-mcp's request context naming CALLER and carrying what the
   call adds to it (CALL-CONTEXT, a map or nil: its trace), or run F unchanged.

   CALLER is this run's trusted agent id (`:agent-id` on the ToolContext), the
   identity the runner holds for the ling whose loop is executing. It is never
   a tool argument, so a model-written `agent_id` cannot move it.

   Binding it EXPLICITLY is the whole point. Ambient context cannot serve: a
   future conveys thread bindings, so a coordinator request's context follows
   work into the pool and a ling's child was attributed to the lead's PARENT
   (`coordinator:1904350`), or — where the pool thread carried nothing — to
   nobody. So the explicit caller OVERRIDES the ambient one, while the rest of
   the ambient map (project-id, directory, a verified credential) is kept.

   hive-mcp is resolved at call time, so hive-agent keeps no compile-time
   dependency on it: absent, or older than this seam, and F runs unchanged —
   the external-client behaviour is preserved."
  [caller call-context f]
  (let [ctx-var (try (requiring-resolve 'hive-mcp.context.request/*request-ctx*)
                     (catch Throwable _ nil))
        caller (some-> caller str not-empty)]
    (if (and caller ctx-var)
      (with-bindings {ctx-var (merge (or (deref ctx-var) {})
                                     call-context
                                     {:agent-id caller
                                      :caller-id caller
                                      :identity {:caller-id caller
                                                 :claimant :server-loop
                                                 :verified? true}})}
        (f))
      (f))))

(defn- stamp-await-owner
  "`flat-args` of an await create the ling `ctx` belongs to makes, stamped with
   its owner (its lineage, cwd, and the run's own model, provider, parent and
   project); any other call's args unchanged. An owner that resumes a run is
   held to what the ling itself may do, whatever command word the call used."
  [ctx tool-name flat-args]
  (let [agent-id (:agent-id ctx)
        stamped  (if (and agent-id (park-owner/await-create? tool-name flat-args))
                   (park-owner/stamp-create-args
                    flat-args (ctx-lineage ctx) (:cwd ctx)
                    (select-keys ctx [:model :provider :parent :project-id]))
                   flat-args)]
    (if (and agent-id (park-owner/run-owner? stamped))
      (park-owner/bound-owner-args stamped (run-bounds/of agent-id (:parent ctx)))
      stamped)))

(defn- tool-message
  "The canonical OpenRouter tool result message for call `id` carrying
   `content`."
  [id content]
  {:role         "tool"
   :tool_call_id id
   :content      content})

(defn- native-handler-for
  "The native handler for `tool-name` under `ctx`, or nil when the name is not
   a native one (delegate instead).

   `request_turns` and `context_retrieve` touch no filesystem, so they stay
   reachable under a sandbox; `context_retrieve` is opt-in (not advertised).
   Every other name takes the tier the ctx selects: the sandboxed table when
   the ctx carries a sandbox, else the native one."
  [^ToolContext ctx tool-name]
  (or (case tool-name
        "request_turns"    native-request-turns
        "park"             native-park
        "context_retrieve" observations/tool-handler
        nil)
      (get (if (:sandbox ctx) sandboxed/handlers native-handlers)
           tool-name)))

(defn- dispatch-native
  "Run an already-gated native call and account for the work it did."
  [^ToolContext ctx {:keys [id tool-name parsed-args native-fn]}]
  (let [run! (fn []
               (let [result (native-fn ctx parsed-args)]
                 (worked/observe! (:agent-id ctx) (:cwd ctx) tool-name parsed-args result)
                 result))
        result (if (= "bash" tool-name)
                 (worked/watched (:agent-id ctx) (or (:working_directory parsed-args) (:cwd ctx)) run!)
                 (run!))]
    (tool-message id (format-result result))))

(defn- delegated-args
  "The args one delegated call hands the executor, and the owned-spawn
   identity it carries:

     :flat-args      parsed args, already flattened before the gates (a
                     sandboxed ling's spawn confined, flat-delegated-args),
                     then an await create stamped with its owner
     :enriched-args  :flat-args with the real owner injected, the call's span
                     named to a command that takes one (`call-trace`) and,
                     for an owned spawn, its session identity marked
     :owned-spawn?   true when this ling owns a spawn call the args name
     :session-id     that spawn's fresh session id, or nil

   `owned-spawn?` is decided on the flattened args BEFORE the await-owner
   stamp, as it always was."
  [^ToolContext ctx tool-name parsed-args]
  (let [agent-id      (:agent-id ctx)
        flat-args     (flat-delegated-args ctx tool-name parsed-args)
        ;; A ling's cider spawn names its owner to Emacs' registry and
        ;; carries a fresh identity marker in the JVM's argv, so the
        ;; ling's end can prove which process is its session.
        owned-spawn?  (and (owned-sessions/ling-owner? agent-id)
                           (owned-sessions/spawn-call? tool-name flat-args))
        session-id    (when owned-spawn? (owned-sessions/new-id))
        ;; An await create a ling makes is owned by the ling as it is
        ;; NOW (its current, possibly resumed, name), so its own park
        ;; and the :parked arm both recognise it.
        stamped-args  (stamp-await-owner ctx tool-name flat-args)
        enriched-args (cond-> (call-trace/arguments ctx tool-name stamped-args)
                        ;; an owned spawn always names the real owner
                        (or owned-spawn?
                            (and agent-id
                                 (not (:agent_id stamped-args))
                                 (catalog/accepts-agent-id? tool-name)))
                        (assoc :agent_id agent-id)
                        owned-spawn? (owned-sessions/mark-spawn-args session-id))]
    {:flat-args     stamped-args
     :enriched-args enriched-args
     :owned-spawn?  owned-spawn?
     :session-id    session-id}))

(defn- call-executor
  "`(execute-fn tool-name enriched-args)`, through both warm-up retries. A
   hive-mcp restart answers a delegated call in one of two ways: the typed
   `warming-up` payload, retried after the delay it names inside ctx's
   :warmup-retry-opts budget (`warmup/call-with-warmup-retry`), or a handler
   timeout while the host warms up, retried with backoff
   (`call-through-warm-up`). Any other answer costs one attempt and no sleep."
  [ctx tool-name execute-fn enriched-args]
  (call-through-warm-up
   ctx tool-name
   (fn [] (warmup/call-with-warmup-retry
           (or (:warmup-retry-opts ctx) {})
           (fn [] (execute-fn tool-name enriched-args))))))

(defn- run-delegated
  "Invoke the delegated executor `execute-fn` for one call and report what it
   did. The owner record is written BEFORE the executor runs. Answers the
   executor's result map."
  [^ToolContext ctx tool-name parsed-args execute-fn]
  (let [agent-id  (:agent-id ctx)
        {:keys [flat-args enriched-args session-id]}
        (delegated-args ctx tool-name parsed-args)
        started-ms (System/currentTimeMillis)
        ;; The owner record must exist BEFORE the executor runs: if this
        ;; JVM dies during the call, the spawn it asked for can outlive
        ;; it (an Emacs/bash child, invisible to swarm.reap-effect) and
        ;; without this row nothing on disk could attribute the survivor
        ;;. Pure bookkeeping: no ports,
        ;; no Emacs, no signals. A nil session-id is a no-op.
        _ (intents/record-intent!
           (intents/intent-row agent-id flat-args started-ms
                               session-id
                               {:parent (:parent ctx)}))
        ;; Mark the call as a ling's, so a handler can refuse lings
        ;; (hive-agent.tools.caller); nil agent-id marks nothing.
        ;; Inside it, hive-mcp's request context names the same trusted
        ;; caller (`with-caller-context`), so a nested spawn is owned by
        ;; the ling that asked for it.
        result (binding [caller/*ling-id* (or agent-id caller/*ling-id*)]
                 (with-caller-context agent-id (call-trace/request-context ctx)
                   #(call-executor ctx tool-name execute-fn enriched-args)))]
    (when (:success result)
      (worked/observe! agent-id (:cwd ctx) tool-name parsed-args (:result result)))
    (owned-sessions/observe-call! agent-id tool-name enriched-args
                                  (owned-sessions/ok-answer? result)
                                  (owned-sessions/answer-text result) started-ms
                                  session-id)
    ;; pin the spawned process's (pid, start instant) once it runs
    (when (and session-id (owned-sessions/row session-id))
      (owned-sessions-effect/pin-later! session-id))
    ;; Settlement needs a WRITTEN ledger row: observe-call! above just
    ;; wrote one if the spawn answered, so that intent is now proven and
    ;; leaves. Without this call intents would accumulate until TTL.
    (when session-id
      (intents/drop-settled! (owned-sessions/ledger)))
    result))

(defn- delegated-content
  "The text of a delegated call's answer: the result's own text on success
   (a raw string, a `:text`, else JSON), else the error, prefixed and routed."
  [tool-name result]
  (if (:success result)
    (let [r (:result result)]
      (cond
        (nil? r)                           "OK"
        (string? r)                        r
        (and (map? r) (string? (:text r))) (:text r)
        :else                              (json/write-str r)))
    (str "Error: " (unknown-tool/with-route tool-name (:error result)))))

(defn- unknown-tool-content
  "The error text for a delegated name the host resolves no executor for."
  [tool-name]
  (str "Error: Unknown tool '" tool-name "'. Available: "
       (str/join ", " (sort (keys (tool-registry))))))

(defn- dispatch-delegated
  "Tier 2: delegate one already-gated call to hive-mcp's executor.
   A sandboxed ctx refuses first: the executor runs in the coordinator,
   unconfined. The executor is ctx's `:resolve-executor` (a 0-arg fn, the test
   seam) when present, else hive-mcp's, soft-resolved; with none the call
   answers unknown-tool."
  [^ToolContext ctx id tool-name parsed-args]
  (if-let [refusal (and (:sandbox ctx)
                        (sandboxed/delegated-refusal (:sandbox ctx) tool-name))]
    (tool-message id refusal)
    (if-let [execute-fn (if-let [resolve-executor (:resolve-executor ctx)]
                          (resolve-executor)
                          (resolve-handler! 'hive-mcp.agent.executor/execute-tool))]
      (tool-message id (delegated-content tool-name
                                         (run-delegated ctx tool-name parsed-args execute-fn)))
      (tool-message id (unknown-tool-content tool-name)))))

(defn- dispatch-tool-call
  "Run one already-gated tool call. See `execute-tool-call`. The delegated
   executor is ctx's `:resolve-executor` (a 0-arg fn, the test seam) when
   present, else hive-mcp's, soft-resolved."
  [^ToolContext ctx id tool-name parsed-args]
  (try
    (if-let [native-fn (native-handler-for ctx tool-name)]
      (dispatch-native ctx {:id id :tool-name tool-name
                            :parsed-args parsed-args :native-fn native-fn})
      (dispatch-delegated ctx id tool-name parsed-args))
    (catch Exception e
      (tool-message id (str "Error: " (.getMessage e))))))

(defn- grant-refusal
  "The grant gate's refusal text for this call, or nil (see `execute-tool-call`)."
  [^ToolContext ctx tool-name parsed-args]
  (grant-gate/check (if (contains? ctx :grant-refusal)
                      (:grant-refusal ctx)
                      (grant-gate/host-refusal-fn))
                    ctx tool-name
                    (when-not (contains? native-handlers tool-name)
                      (grant-gate/command-of parsed-args))))

(def ^:private sandbox-refusal-text
  "Error: refused: sandbox backend unavailable; a tool call never runs unconfined")

(defn- record-decision!
  "Record DECISION (:decision/* keys) on the call facts HOLDER holds, unless
   one is already there: the first decision of a call wins, so a batch that
   gave up on the call and the call's own worker agree on it. No-op for a
   nil holder or decision."
  [holder decision]
  (when (and holder decision)
    (swap! holder #(if (:decision %) % (assoc % :decision decision)))))

(defn- gate-call
  "The pre-dispatch gates for one parsed CALL, in order grant, sandbox,
   guard: {:refusal text :decision d} when one refuses (a guard deny keeps
   its :gate too), else {:gate g :decision d}, g the guard's `judge`
   outcome (its :verdict :warn appends :text to the result)."
  [^ToolContext ctx {:keys [tool-name parsed-args]}]
  (if-let [refused (grant-refusal ctx tool-name parsed-args)]
    {:refusal refused :decision (guard-gate/gate-decision :grant refused)}
    (if (and (:sandbox ctx) (not (sandbox-port/available? (:sandbox-runner ctx))))
      {:refusal  sandbox-refusal-text
       :decision (guard-gate/gate-decision :sandbox sandbox-refusal-text)}
      (let [gate (guard-gate/judge (or (:guard-decide ctx) (guard-gate/host-decide-fn))
                                   ctx tool-name parsed-args)]
        (cond-> {:gate gate :decision (:decision gate)}
          (= :deny (:verdict gate)) (assoc :refusal (:text gate)))))))

(defn- run-gated
  "Run one parsed CALL ({:id :tool-name :parsed-args :holder}) through the
   gates (`gate-call`) and dispatch (see `execute-tool-call`). The gate
   outcome's decision is recorded on the call's holder BEFORE dispatch, so
   the observation carries it even when the dispatch throws."
  [^ToolContext ctx {:keys [id tool-name parsed-args holder] :as call}]
  (let [{:keys [refusal gate decision]} (gate-call ctx call)]
    (record-decision! holder decision)
    (if refusal
      {:role "tool" :tool_call_id id :content refusal}
      (cond-> (result-cap/cap-message (dispatch-tool-call ctx id tool-name parsed-args))
        (= :warn (:verdict gate)) (update :content #(str % "\n\n" (:text gate)))))))

(defn- run-call
  "Run one parsed CALL ({:id :tool-name :parsed-args :holder}): first-class
   carto tools are TRANSLATED into the `code` call they stand for before any
   gate runs (hive-agent.tools.carto-tools), so the grant gate, run scope and
   guard judge a carto verb, never a new name; native file_write and the
   host `edit` on existing Clojure source answer with the carto tool to use
   and run nothing (unsandboxed lings only: a sandboxed ling has no
   delegated carto to be sent to). Everything else goes straight to
   `run-gated`. Every refusal records its decision on the call's holder."
  [^ToolContext ctx {:keys [id tool-name parsed-args holder] :as call}]
  (cond
    (contains? carto-tools/tool-names tool-name)
    (let [{:keys [error tool args]} (carto-tools/translate tool-name parsed-args (:cwd ctx))]
      (if error
        (do (record-decision! holder (guard-gate/gate-decision :carto-translate error))
            {:role "tool" :tool_call_id id :content (str "Error: " error)})
        (run-gated ctx (assoc call :tool-name tool :parsed-args args))))

    :else
    (if-let [text (and (not (:sandbox ctx)) (carto-tools/redirect tool-name parsed-args))]
      (do (record-decision! holder (guard-gate/gate-decision :carto-redirect text))
          {:role "tool" :tool_call_id id :content text})
      (run-gated ctx call))))

(defn- run-observed
  "`run-call` for one call, observed: its facts drawn once at start
   (`observation/start-call`) and at end (`observation/end-call`), reported
   as the tool observation and stamped on the result. HOLDER (an atom, or
   nil: then a private one) holds the facts from start to end, the call's
   guard/permission :decision included (recorded by the gates), so
   `run-batch` can stamp them on the stand-in of a call lost to an Error or
   a timeout. Parsed args are flattened (`flatten-call-args`) BEFORE any gate
   runs; the observation start-call keeps the RAW parsed args, because the
   record shows what was asked. A call still carrying extra_params after
   that one unwrap (nested or ambiguous) is refused unrun and recorded
   :extra-params. A Throwable is observed, then rethrown; one thrown before
   any gate decided is recorded as :unjudged :gate-threw, so every path
   carries a decision."
  [ctx {:keys [tool-name parsed-args] :as spec} holder]
  (let [holder (or holder (atom nil))
        flat   (flatten-call-args parsed-args)
        ctx    (call-trace/with-call
                ctx (reset! holder (observation/start-call ctx tool-name parsed-args)))
        ended! #(swap! holder observation/end-call)
        result (try (if (nil? flat)
                      (do (record-decision! holder (guard-gate/gate-decision
                                                    :extra-params nested-extra-params-refusal))
                          {:role "tool" :tool_call_id (:id spec)
                           :content nested-extra-params-refusal})
                      (run-call ctx (assoc spec :parsed-args flat :holder holder)))
                    (catch Throwable t
                      (record-decision! holder (guard-gate/unjudged :gate-threw 0))
                      (observation/observe! ctx (ended!) t)
                      (throw t)))
        ended  (ended!)]
    (observation/observe! ctx ended (:content result))
    (observation/stamp-result result ended)))

(defn execute-tool-call
  "Execute a single OpenRouter tool call against an explicit ToolContext.

   Gates, in order, before anything runs:
   1. Grant: the ling's capability grant (`hive-agent.tools.grant-gate/check`,
      or `:grant-refusal` on ctx), keyed on ctx's agent id, never on the
      arguments. A refusal answers with the refusal text.
   2. Sandbox: a ctx with a :sandbox policy whose runner is not available
      (unknown backend, failed constructor, host that cannot confine) refuses
      every tool call; nothing ever runs unconfined.
   3. Guard: the host guard seam (`hive-agent.tools.guard-gate/check`, or
      `:guard-decide` on ctx). A deny answers with the refusal and never runs
      the tool; a warn runs it and appends the advisory.

   Dispatch:
   1. If tool has a native handler → call it directly in JVM with ctx
   2. If tool is delegated → route through hive-mcp executor, injecting
      agent-id into every tool whose schema declares one
   3. Unknown tool → return error

   Observation: this is the one choke point of both tiers and of gate
   denials, so every call is timed and reported as a tool observation
   (`hive-agent.tools.observation`) to the host's
   `hive-mcp.server.routes.middleware/emit-observation!`, soft-resolved; ctx's
   `:emit-observation` (a 1-arg fn, nil for none) replaces it. Absent, nothing
   is reported; an emitter that throws never changes the result.

   Trace join (`run-observed`): the observation and the result metadata
   (OTel) carry the same start/end facts and W3C ids; `holder` (3-arity)
   receives them for `run-batch`.

   Returns OpenRouter tool result message:
     {:role \"tool\" :tool_call_id id :content \"result string\"}

   Never throws — all exceptions are caught and returned as error content.

   Thread-safe: ctx is an immutable value, no dynamic bindings. Safe to
   invoke concurrently via pmap/bounded-pmap without bound-fn wrapping."
  ([ctx tc] (execute-tool-call ctx tc nil))
  ([^ToolContext ctx {:keys [id function]} holder]
   (run-observed ctx {:id id :tool-name (:name function)
                      :parsed-args (parse-arguments (:arguments function))}
                 holder)))

(defn- piggyback-drain-fn
  "The piggyback drain for a batch: ctx's `:drain-fn`, else hive-mcp's tap,
   soft-resolved."
  [ctx]
  (or (:drain-fn ctx)
      (fn [agent-id project-id]
        (when-let [f (requiring-resolve 'hive-mcp.channel.piggyback-tap/drain-all!)]
          (f agent-id project-id)))))

(defn- drain-piggyback!
  "Drain pending piggyback text for `ctx`'s agent-id, or nil when there is
   no agent-id, no drain, or nothing pending. Never throws."
  [ctx]
  (when-let [agent-id (:agent-id ctx)]
    (try
      ((piggyback-drain-fn ctx) agent-id (:project-id ctx))
      (catch Throwable t
        (log/debug t "[bridge] piggyback drain suppressed" {:agent-id agent-id})
        nil))))

(defn- append-piggyback
  "Append `text` to the LAST tool result's :content. Returns the results
   unchanged when `text` is blank or there are no results."
  [results text]
  (let [results (vec results)]
    (if (and (seq results) (string? text) (not (str/blank? text)))
      (let [i (dec (count results))]
        (assoc results i (arrival/append-content (nth results i) text)))
      results)))

(def ^:private default-batch-timeout-ms
  "Per-call timeout for a tool batch when ctx carries no :tool-timeout-ms."
  60000)

(def ^:private call-grace-ms
  "Headroom over a call's own timeout_ms: a native tool enforces that deadline
   itself and then needs a moment to kill the process and collect its output,
   so the batch must outwait it to receive the tool's own answer."
  2000)

(def ^:private max-call-wait-ms
  "Longest the batch waits for any one call, whatever timeout_ms it asked
   for: a model-chosen timeout_ms of an hour must not hold the whole turn for
   an hour. A call that needs longer runs detached and is polled."
  900000)

(def ^:private implied-timeout-ms
  "The deadline a native tool enforces when the call names no timeout_ms.
   The batch waits for it (plus grace) so a call does not die in a batch at
   a deadline it would have survived alone."
  {"bash" native-bash-default-timeout-ms})

(defn- requested-timeout-ms
  "The timeout_ms a tool call asked for, as a positive long no larger than
   max-call-wait-ms, or nil. Never throws: a value too large for a long
   (1e20, a BigInt) saturates instead of failing the whole batch."
  [{:keys [function]}]
  (let [t (try (:timeout_ms (parse-arguments (:arguments function)))
               (catch Exception _ nil))
        d (cond (number? t) (double t)
                (string? t) (some-> (parse-double (str/trim t)))
                :else       nil)]
    (when (and d (not (Double/isNaN d)) (pos? d))
      (long (min d (double max-call-wait-ms))))))

(defn- call-wait-ms
  "How long the batch waits for one call: its own timeout_ms plus grace when
   it named one, else the deadline its tool enforces by default (native bash:
   120000) plus grace, else the batch default. A call is never cut short by
   the batch default, and never waited on longer than max-call-wait-ms plus
   grace."
  [{:keys [function] :as tc} batch-timeout-ms]
  (if-let [t (or (requested-timeout-ms tc)
                 (get implied-timeout-ms (:name function)))]
    (max batch-timeout-ms (+ (min t max-call-wait-ms) call-grace-ms))
    batch-timeout-ms))

(defn- lost-call-text
  "The answer for a call the batch lost. Says what was asked for, how long
   the bridge waited, whether the tool had started, and the next step, so a
   slow command is told apart from one that sat queued."
  [{:keys [function] :as tc} {:keys [wait-ms elapsed-ms started? cause]}]
  (let [asked (requested-timeout-ms tc)]
    (str "Error: tool '" (:name function) "' "
         (or cause "timed out with no result")
         ": requested timeout " (or asked wait-ms) " ms"
         (when-not asked " (bridge default; the call named no timeout_ms)")
         ", bridge waited " wait-ms " ms, elapsed " elapsed-ms " ms, started? "
         (boolean started?) ". "
         (if started?
           (str "It may still be running: check for side effects before you retry; "
                "for a long job raise timeout_ms or run it detached.")
           (str "It never started (queued behind other calls in this batch): "
                "retry it alone, or raise timeout_ms.")))))

(defn- missing-result
  "Canonical tool result standing in for a call the batch lost: it timed out,
   or threw something `execute-tool-call` does not catch (an Error). Every
   tool_call must be answered by a tool message carrying its own id."
  [{:keys [id] :as tc} facts]
  {:role         "tool"
   :tool_call_id id
   :content      (lost-call-text tc facts)})

(defn- timed-tool-call
  "`execute-tool-call`, its result carrying the call's wall time in ms as
   metadata (`transcript.entry/duration-meta-key`), so the transcript can say
   how long each tool took. Metadata: no wire codec sends it. `holder` is
   handed to `execute-tool-call` (the call's start facts land there)."
  [ctx tc holder]
  (let [t0 (System/nanoTime)
        r  (execute-tool-call ctx tc holder)]
    (if (map? r)
      (vary-meta r assoc :tool/duration-ms (quot (- (System/nanoTime) t0) 1000000))
      r)))

(def ^:private batch-concurrency
  "Tool calls of one batch run at most this many at once."
  3)

(defn- ms-since [t0-ns] (quot (- (System/nanoTime) t0-ns) 1000000))

(defn- lost-facts
  "The circumstances a lost call is answered with: how long the batch waited
   for it, how long it ran, and whether it had started."
  [started-at wait-ms t0]
  {:wait-ms wait-ms :elapsed-ms (ms-since t0) :started? (some? @started-at)})

(defn- call-deadline-ns
  "The instant a call must be answered by: its own wait from when it started,
   else the batch's deadline."
  [started-at wait-ms batch-deadline]
  (if-let [s @started-at] (+ s (* wait-ms 1000000)) batch-deadline))

(defn- await-call
  "Wait for one submitted call. A started call gets its own wait from the
   moment it started; one still queued waits until the batch deadline. On
   expiry the call is cancelled and answered by `missing-result` with the
   facts of what happened. An interrupt of the waiting thread (a coordinator
   abort) cancels the call and is rethrown, never swallowed.

   `call` is {:tc :fut :started-at :wait-ms :t0 :deadline}: the tool call, its
   Future, the atom holding its start instant (nil while queued), the wait it
   was given, the batch's t0 and the batch deadline."
  [{:keys [tc fut started-at wait-ms t0 deadline]}]
  (loop []
    (if (.isDone fut)
      (try (.get fut)
           (catch Throwable _ (missing-result tc (lost-facts started-at wait-ms t0))))
      (let [now      (System/nanoTime)
            deadline (call-deadline-ns started-at wait-ms deadline)]
        (if (>= now deadline)
          (do (.cancel fut true)
              (missing-result tc (lost-facts started-at wait-ms t0)))
          (do (try (.get fut (min 50 (max 1 (quot (- deadline now) 1000000)))
                         java.util.concurrent.TimeUnit/MILLISECONDS)
                   (catch java.util.concurrent.TimeoutException _ nil)
                   (catch InterruptedException e
                     (.cancel fut true)
                     (throw e))
                   (catch Throwable _ nil))
              (recur)))))))

(def ^:private single-call-timeout-ms
  "How long the bridge waits for a lone tool call that names no timeout_ms and
   whose tool enforces no deadline of its own (a delegated hive-mcp tool,
   clojure_eval, read_file), when ctx carries no :tool-timeout-ms. Longer than
   the multi-call default, so a slow call that used to run unbounded alone is
   not cut at 60 s. Shorter than the run's stall watch (300 s), so the ling
   sees a timeout error before the coordinator reads the run as blocked
   (BRIDGE-HANG, frictions)."
  240000)

(defn- batch-default-ms
  "The wait the batch gives a call that named no timeout_ms and whose tool
   enforces no deadline of its own: ctx's :tool-timeout-ms, else the lone-call
   default for a single call, else the batch default."
  [ctx tool-calls]
  (or (:tool-timeout-ms ctx)
      (if (= 1 (count tool-calls)) single-call-timeout-ms default-batch-timeout-ms)))

(defn- call-pool
  "A daemon worker pool for a batch of `n` calls, at most `batch-concurrency`
   threads wide. Return-hinted so the compiler resolves the pool's `.submit`
   statically: reflecting, it picks the Runnable overload, whose Future.get is
   nil, and every call would answer as lost."
  ^java.util.concurrent.ExecutorService [n]
  (java.util.concurrent.Executors/newFixedThreadPool
   (int (min batch-concurrency n))
   (reify java.util.concurrent.ThreadFactory
     (newThread [_ r]
       (doto (Thread. ^Runnable r "hive-agent-tool-call")
         (.setDaemon true))))))

(defn- stamp-lost
  "Stand-in result R carrying the facts of the call HOLDER holds (its start
   facts and W3C ids, ended now unless it already ended, and its decision),
   so the history-bound record of a lost call names the span its Tool Flow
   frame carries. A call no gate had decided yet when the batch gave up on
   it is recorded as :unjudged :timeout (first decision wins, so the call's
   own observation agrees). A call that never started keeps R's content and
   gets only that decision."
  [r holder]
  (if (some-> holder deref)
    (do (record-decision! holder (guard-gate/unjudged :timeout 0))
        (observation/stamp-result r (observation/end-call @holder)))
    (vary-meta r assoc :tool/decision (guard-gate/unjudged :timeout 0))))

(defn- canonical-result
  "The canonical tool result for call TC: R when it is one (stamped with the
   call's facts from HOLDER when R carries none), else `missing-result`
   standing in for it with the lost-call FACTS, stamped the same way."
  [tc r facts holder]
  (if (and (map? r) (= "tool" (:role r)))
    (if (observation/stamped? r) r (stamp-lost r holder))
    (stamp-lost (missing-result tc facts) holder)))

(defn- failed-call-result
  "The answer for a call whose handler threw something `execute-tool-call` does
   not catch (an Error): the failure named, with the lost-call FACTS, stamped
   with the call's facts from HOLDER (`stamp-lost`)."
  [tc facts ^Throwable t holder]
  (stamp-lost (missing-result tc (assoc facts
                                        :started? true
                                        :cause (str "failed: " (.getName (class t))
                                                    ": " (ex-message t))))
              holder))

(defn- run-batch
  "Run `tool-calls` against ctx: one canonical tool result per call, in order.

   Every call, a lone one included, runs on a worker thread and is waited on
   with a deadline, so a tool that never answers can never hold the turn: the
   ling gets a timeout error naming the tool instead. Each call is waited on
   for ITS OWN timeout_ms (plus grace) when it names one, else for the deadline
   its tool enforces by default, else for ctx's :tool-timeout-ms (default
   60000 in a batch, single-call-timeout-ms for a lone call): the default
   never cuts short a call that asked for longer. A call still queued when the
   batch's deadline passes, one that outlived its wait, and a Throwable
   `execute-tool-call` does not catch (an Error) are each answered by an error
   naming the requested timeout, the elapsed time, whether the call started,
   and the next step. A call given up on is cancelled (its thread
   interrupted; native bash then kills its process tree)."
  [ctx tool-calls]
  (if (empty? tool-calls)
    []
    (let [batch-ms (batch-default-ms ctx tool-calls)
          t0       (System/nanoTime)
          run-one  (fn [{:keys [function] :as tc} wait-ms started-at holder]
                     (try (timed-tool-call ctx tc holder)
                          (catch Throwable t
                            (log/warn t "[bridge] tool call failed outside its handler"
                                      {:tool (:name function)})
                            (failed-call-result tc (lost-facts started-at wait-ms t0) t holder))))
          waits    (mapv #(call-wait-ms % batch-ms) tool-calls)
          waves    (long (Math/ceil (/ (count tool-calls) (double batch-concurrency))))
          deadline (+ t0 (* (reduce max waits) waves 1000000))
          pool     (call-pool (count tool-calls))
          [starts holders] (repeatedly 2 #(mapv (fn [_] (atom nil)) tool-calls))]
      (try
        (let [futs (mapv (fn [tc w started-at holder]
                           (.submit pool ^java.util.concurrent.Callable
                                    ;; bound-fn: the call sees the caller's
                                    ;; dynamic bindings, as it did when a
                                    ;; lone call ran on the caller's thread.
                                    ;; bound-fn* (a call, not the macro) so the
                                    ;; Callable hint survives and submit is
                                    ;; not resolved to submit(Runnable).
                                    (bound-fn* (fn []
                                                 (reset! started-at (System/nanoTime))
                                                 (stall-probe/call-registered
                                                  (:agent-id ctx) :tool
                                                  #(run-one tc w started-at holder))))))
                         tool-calls waits starts holders)]
          (mapv (fn [tc fut w started-at holder]
                  (canonical-result
                   tc
                   (await-call {:tc tc :fut fut :started-at started-at
                                :wait-ms w :t0 t0 :deadline deadline})
                   (lost-facts started-at w t0) holder))
                tool-calls futs waits starts holders))
        (finally (.shutdownNow pool))))))

(defn execute-tool-calls
  "Execute multiple tool calls with bounded parallelism against a ToolContext.

   Arguments:
     ctx        - ToolContext record (cwd, agent-id, ling-id, project-id);
                  :tool-timeout-ms on it overrides the per-call batch timeout
     tool-calls - Vector of OpenRouter tool call maps
                  [{:id \"call_1\" :function {:name \"read_file\" :arguments \"{...}\"}}]

   Returns vector of tool result messages, exactly one canonical
   {:role \"tool\" :tool_call_id id ...} per call, in call order: a call that
   timed out or threw an Error is answered by an error result, never by nil.
   The LAST one carries any piggyback pending for ctx's agent-id, appended to
   its :content; `:drain-fn` on ctx overrides where that text comes from.

   Thread-safety: ctx is captured as an ordinary value in the closure passed
   to bounded-pmap. No dynamic bindings, safe across future/pmap boundaries
   without bound-fn."
  [^ToolContext ctx tool-calls]
  ;; Arrival compression (:arrival-fn, hive-agent.compress.arrival/compressor)
  ;; rewrites the batch BEFORE the piggyback is appended, so a message to the
  ;; ling is never elided. Absent, the batch is what the tools printed.
  (let [ctx     (or ctx empty-context)
        results (run-batch ctx tool-calls)
        arrive  (:arrival-fn ctx)]
    (append-piggyback (if arrive (vec (arrive tool-calls results)) results)
                      (drain-piggyback! ctx))))

;; =============================================================================
;; Contracts — inert data until a scoped malli.instrument enables them
;;
;; ToolResult refines the LLM seam's canonical message, so these contracts are
;; what ties the two subsystems together: whatever the bridge returns is, by
;; construction, something the wire codec can convert.
;; =============================================================================

(m/=> execute-tool-call [:=> [:cat :any :map] tschema/ToolResult])
(m/=> execute-tool-calls [:=> [:cat :any [:sequential :map]]
                          [:vector tschema/ToolResult]])
(m/=> available-tools [:=> [:cat] [:set :string]])

;; =============================================================================
;; Introspection
;; =============================================================================

(defn available-tools
  "Return set of tool names available through this bridge."
  []
  (set (keys (tool-registry))))

(defn bridge-status
  "Return status of the bridge including handler resolution state."
  []
  (let [registry (tool-registry)]
    {:available-tools    (set (keys registry))
     :native-tools       (set (keys native-handlers))
     :delegated-tools    (set (keys (filter #(= :delegated (:tier (val %))) registry)))
     :cached-handlers    (count @resolved-handlers)
     :executor-resolved? (boolean
                          (get @resolved-handlers
                               'hive-mcp.agent.executor/execute-tool))}))
