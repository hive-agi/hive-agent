(ns hive-agent.tools.definitions
  "Tool definitions in OpenRouter/OpenAI function calling format.

   These schemas tell the LLM what tools are available and how to call them.
   Each definition follows the OpenAI tool format that OpenRouter expects:
     {:type \"function\"
      :function {:name        \"tool_name\"
                 :description \"What the tool does\"
                 :parameters  {JSON Schema object}}}

   Two tiers:
   - Native tools (read_file, file_write, glob_files, grep, bash, clojure_eval)
     — declared below, implemented in-JVM by hive-agent.tools.bridge, always
       available.
   - Delegated tools — NOT declared here. `hive-agent.tools.catalog` projects
     them from the host executor's live registry, which is what makes the
     advertised set a subset of the dispatchable one by construction rather
     than by two lists agreeing. Off-host only the native tier is advertised."
  (:require [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.carto-tools :as carto-tools]))

;; =============================================================================
;; Native Tool Schemas (Tier 1 — JVM-native)
;; =============================================================================

(def read-file-schema
  {:type "function"
   :function {:name "read_file"
              :description "Read the contents of a file. Returns the file content as text. Supports offset and limit for reading specific line ranges. For Clojure source (.clj .cljs .cljc .bb) use read_form {file, name} for one form and carto_search to find a definition."
              :parameters {:type "object"
                           :properties {:path {:type "string"
                                               :description "Absolute path to the file to read"}
                                        :offset {:type "integer"
                                                 :description "Line number to start from (0-indexed, optional)"}
                                        :limit {:type "integer"
                                                :description "Max lines to read (optional, default: all)"}}
                           :required ["path"]}}})

(def file-write-schema
  {:type "function"
   :function {:name "file_write"
              :description "Write content to a file. Creates parent directories if needed. Overwrites existing content. Creates new files of any kind; an EXISTING Clojure file is refused: change it with write_form / insert_form / delete_form / ns_edit."
              :parameters {:type "object"
                           :properties {:file_path {:type "string"
                                                    :description "Absolute path to write"}
                                        :content {:type "string"
                                                  :description "Content to write"}}
                           :required ["file_path" "content"]}}})

(def grep-schema
  {:type "function"
   :function {:name "grep"
              :description "Search for patterns in files using ripgrep. Supports regex patterns."
              :parameters {:type "object"
                           :properties {:pattern {:type "string"
                                                  :description "Regex pattern to search for"}
                                        :path {:type "string"
                                               :description "Directory or file to search in (default: cwd)"}
                                        :include {:type "string"
                                                  :description "File pattern to include (e.g. *.clj)"}
                                        :max_results {:type "integer"
                                                      :description "Maximum results to return (default: 100)"}}
                           :required ["pattern"]}}})

(def glob-files-schema
  {:type "function"
   :function {:name "glob_files"
              :description "Find files matching a glob pattern. Returns list of matching file paths."
              :parameters {:type "object"
                           :properties {:pattern {:type "string"
                                                  :description "Glob pattern (e.g. **/*.clj)"}
                                        :path {:type "string"
                                               :description "Root directory (default: cwd)"}}
                           :required ["pattern"]}}})

(def bash-schema
  {:type "function"
   :function {:name "bash"
              :description "Execute a bash shell command. Returns stdout and exit code. Only for what no tool covers (build, test runners, process checks). Read files with read_file / read_form, search with grep / glob_files / carto_search, git with the git tool; never `cd X && cat/sed/grep`."
              :parameters {:type "object"
                           :properties {:command {:type "string"
                                                  :description "The shell command to execute"}
                                        :timeout_ms {:type "integer"
                                                     :description "Max execution time in ms (default: 120000)"}
                                        :working_directory {:type "string"
                                                            :description "Directory to run in (optional)"}}
                           :required ["command"]}}})

(def clojure-eval-schema
  {:type "function"
   :function {:name "clojure_eval"
              :description (str "Evaluate Clojure code WHERE YOU WORK, never in the coordinator by default. "
                                "Target: the nREPL of the project at your working directory; "
                                "cljw inside your sandbox when you are sandboxed; the coordinator JVM only when your "
                                "spawn explicitly opted in. The project nREPL is resolved on every call, in order: "
                                "1. the port argument, 2. the live CIDER session whose project-dir contains your worktree "
                                "(the git tree you write to or spawned a session in, else your working directory; the "
                                "longest project-dir wins), 3. that worktree's .nrepl-port. With none, the call "
                                "is refused and names the sessions that exist (nothing is spawned and no other "
                                "project's nREPL is used): start your "
                                "worktree's nREPL, which writes .nrepl-port, or pass port. Every result starts with "
                                "a line naming the target it ran in, and every eval is reported to the coordinator. "
                                "Multiple top-level forms allowed. Returns the printed value (=> ...) plus any stdout.")
              :parameters {:type "object"
                           :properties {:code {:type "string"
                                               :description "Clojure forms to evaluate"}
                                        :port {:type "integer"
                                               :description "nREPL port for this call only, reached directly (no editor session needed). Omit to use <working directory>/.nrepl-port."}}
                           :required ["code"]}}})

(def request-turns-schema
  {:type "function"
   :function {:name "request_turns"
              :description (str "Ask for MORE TURNS or MORE TIME before you run out. Your run has a lease of turns, and "
                                "sometimes a wall clock; when either is spent the run stops and unposted work is lost. "
                                "Call this when you can see you need more than you have left: say how many, why, and what "
                                "you have completed so far. What your lease can still give comes at once. Beyond it, and "
                                "for any minutes, your request is a plea to your supervisor: KEEP WORKING, the answer "
                                "arrives as a message on a later turn (yes, a smaller grant, no, split the work, or end). "
                                "Ask early, with evidence of progress. One plea at a time; do not repeat it.")
              :parameters {:type "object"
                           :properties {:turns {:type "integer"
                                                :description "How many additional turns you need (omit when you only need minutes)"}
                                        :minutes {:type "integer"
                                                  :description "How many more minutes of wall clock you need, for a run that has a time budget"}
                                        :reason {:type "string"
                                                 :description "Why the remaining work needs them (concrete: what is left, why it takes that many)"}
                                        :progress {:type "string"
                                                   :description "What you have completed and verified so far"}
                                        :borrow_from {:type "string"
                                                      :description "Take the turns from another agent's lease instead of asking for new ones: \"parent\", or the id of a sibling ling under the same parent"}}
                           :required ["reason"]}}})

(def park-schema
  {:type "function"
   :function {:name "park"
              :description (str "End this run on purpose and wait for an event, instead of polling. Create the await "
                                "first (it returns an awaiter id), then call park with that id and stop: this run ends "
                                "at once, costs nothing while it waits, and resumes at exactly this point, with the "
                                "event's payload as your next message, when the awaiter fires. Call it as your only "
                                "tool call of the turn; do not call it to give a final answer.")
              :parameters {:type "object"
                           :properties {:awaiter_id {:type "string"
                                                     :description "The id of the await this run waits on"}
                                        :reason {:type "string"
                                                 :description "One line: what you are waiting for"}}
                           :required ["awaiter_id"]}}})

;; =============================================================================
;; Delegated Tool Schemas (Tier 2 — routed to the host executor)
;;
;; NOT written here. They are projected from the host's live tool registry by
;; `hive-agent.tools.catalog`, so the model is offered exactly the tools the
;; executor can dispatch. See that namespace's contract.
;; =============================================================================

;; =============================================================================
;; Aggregation
;; =============================================================================

(def native-tool-schemas
  "Native JVM tools: always available."
  [read-file-schema
   file-write-schema
   grep-schema
   glob-files-schema
   bash-schema
   clojure-eval-schema
   request-turns-schema
   park-schema])

(defn carto-tool-schemas
  "The first-class carto tools (hive-agent.tools.carto-tools), offered only
   when the host dispatches `code`: each one is translated into a `code`
   carto call, so without that tool they could only fail."
  []
  (if (contains? (catalog/delegated-names) "code")
    (mapv carto-tools/schemas (sort carto-tools/tool-names))
    []))

(defn tool-definitions
  "Returns vector of OpenRouter tool schemas offered to the LLM.

   Native schemas are declared in this namespace; delegated ones are PROJECTED
   from the host's live registry, so the advertised set can never exceed the
   set the executor can dispatch. Recomputed per call — a value captured at
   load time would freeze the registry as it stood before the addons mounted.
   The first-class carto tools ride between them (`carto-tool-schemas`).

   A name is offered EXACTLY ONCE, native winning: the bridge tries its native
   handlers first, so if a host ever registers a tool under a native name the
   native one is what actually runs, and two schemas sharing a name is not a
   payload the wire accepts anyway.

   Optionally filter by tool names:
     (tool-definitions)                    ;; all tools
     (tool-definitions #{\"read_file\"})   ;; specific tools only"
  ([]
   (let [own        (into native-tool-schemas (carto-tool-schemas))
         own-names  (into #{} (map #(get-in % [:function :name])) own)]
     (into own
           (remove #(contains? own-names (get-in % [:function :name])))
           (catalog/delegated-schemas))))
  ([tool-names]
   (let [all (tool-definitions)]
     (if tool-names
       (filterv #(contains? tool-names (get-in % [:function :name])) all)
       all))))

(defn tool-names
  "Returns set of all advertised tool names."
  []
  (into #{} (map #(get-in % [:function :name])) (tool-definitions)))
