(ns hive-agent.kg.extractor
  "Extract structured KG nodes from agent turn data.

   Parses LLM responses and tool results to produce typed nodes
   for the per-agent Knowledge Graph. This is the 'extract' phase
   of the KG-Compression FSM.

   ## Extraction Rules

   Tool calls produce typed nodes based on tool name:
   - read_file  → :file-state   (path + content summary)
   - grep       → :search-result (pattern + matches summary)
   - glob_files → :search-result (pattern + files found)
   - bash       → :command-result (command + output summary)
   - file_write → :file-mutation  (path + content hash)
   - memory     → :tool-result    (operation + result)
   - kg         → :tool-result    (operation + result)
   - Other      → :tool-result    (generic)

   LLM assistant content → :reasoning node (conclusions + analysis)

   ## Content Summarization

   Raw tool results can be enormous (entire file contents, grep output).
   The extractor SUMMARIZES to keep nodes compact:
   - File contents: first/last N lines + line count
   - Grep output: match count + first N matches
   - Bash output: first N chars + exit code
   - All nodes: hard cap at `max-node-content-chars`"
  (:require [clojure.string :as str]
            [clojure.data.json :as json]
            [malli.core :as m]
            [hive-agent.kg.schema :as kgschema]))

;; =============================================================================
;; Configuration
;; =============================================================================

(def ^:private ^:const max-node-content-chars
  "Maximum characters in a single node's content.
   Keeps KG compact for reconstruction."
  500)

(def ^:private ^:const max-file-preview-lines
  "Lines to keep from file contents for file-state nodes."
  10)

(def ^:const max-reasoning-chars
  "Maximum chars from LLM content for reasoning node."
  800)

;; =============================================================================
;; Content Summarization
;; =============================================================================

(defn- truncate
  "Truncate string to max-chars, adding ... suffix if truncated."
  [s max-chars]
  (if (and s (> (count s) max-chars))
    (str (subs s 0 (- max-chars 3)) "...")
    (or s "")))

(defn- summarize-file-content
  "Summarize file content: first N lines + total line count."
  [content path]
  (if (str/blank? content)
    (str "File: " path " (empty)")
    (let [lines      (str/split-lines content)
          total      (count lines)
          preview    (str/join "\n" (take max-file-preview-lines lines))
          truncated? (> total max-file-preview-lines)]
      (str "File: " path " (" total " lines)"
           (when truncated? (str " [showing first " max-file-preview-lines "]"))
           "\n" (truncate preview max-node-content-chars)))))

(defn- summarize-grep-output
  "Summarize grep results: match count + first matches."
  [output pattern]
  (let [lines (when-not (str/blank? output)
                (str/split-lines output))
        match-count (count lines)]
    (truncate
     (str "Grep '" pattern "': " match-count " result lines\n"
          (str/join "\n" (take 5 lines)))
     max-node-content-chars)))

(defn- summarize-bash-output
  "Summarize bash output: exit code + truncated stdout."
  [output command]
  (truncate
   (str "$ " (truncate command 80) "\n" (or output "(no output)"))
   max-node-content-chars))

;; =============================================================================
;; Tool Call Argument Parsing
;; =============================================================================

(defn- parse-tool-args
  "Parse tool call arguments from JSON string or map."
  [arguments]
  (cond
    (map? arguments)    arguments
    (string? arguments) (if (str/blank? arguments)
                          {}
                          (try
                            (json/read-str arguments :key-fn keyword)
                            (catch Exception _ {})))
    :else               {}))

;; =============================================================================
;; Per-Tool Extractors
;; =============================================================================

(defn- extract-read-file
  "Extract :file-state node from a read_file tool call + result."
  [tool-call tool-result turn]
  (let [args (parse-tool-args (get-in tool-call [:function :arguments]))
        path (:path args)
        content (:content tool-result)]
    {:type    :file-state
     :content (summarize-file-content content path)
     :turn    turn
     :meta    {:path    path
               :tool    "read_file"
               :lines   (count (str/split-lines (or content "")))}}))

(defn- extract-grep
  "Extract :search-result node from a grep tool call + result."
  [tool-call tool-result turn]
  (let [args    (parse-tool-args (get-in tool-call [:function :arguments]))
        pattern (:pattern args)
        output  (:content tool-result)]
    {:type    :search-result
     :content (summarize-grep-output output pattern)
     :turn    turn
     :meta    {:pattern  pattern
               :path     (:path args)
               :tool     "grep"}}))

(defn- extract-glob
  "Extract :search-result node from a glob_files tool call + result."
  [tool-call tool-result turn]
  (let [args    (parse-tool-args (get-in tool-call [:function :arguments]))
        pattern (:pattern args)
        content (:content tool-result)]
    {:type    :search-result
     :content (truncate
               (str "Glob '" pattern "': " content)
               max-node-content-chars)
     :turn    turn
     :meta    {:pattern pattern
               :path    (:path args)
               :tool    "glob_files"}}))

(defn- extract-bash
  "Extract :command-result node from a bash tool call + result."
  [tool-call tool-result turn]
  (let [args    (parse-tool-args (get-in tool-call [:function :arguments]))
        command (:command args)
        output  (:content tool-result)]
    {:type    :command-result
     :content (summarize-bash-output output command)
     :turn    turn
     :meta    {:command (truncate command 200)
               :tool    "bash"}}))

(defn- extract-file-write
  "Extract :file-mutation node from a file_write tool call + result."
  [tool-call tool-result turn]
  (let [args    (parse-tool-args (get-in tool-call [:function :arguments]))
        path    (:file_path args)
        content (:content tool-result)]
    {:type    :file-mutation
     :content (truncate
               (str "Wrote: " path "\n" (or content "OK"))
               max-node-content-chars)
     :turn    turn
     :meta    {:path path
               :tool "file_write"}}))

(defn- extract-generic-tool
  "Extract :tool-result node from any other tool call."
  [tool-call tool-result turn]
  (let [tool-name (get-in tool-call [:function :name])
        content   (:content tool-result)]
    {:type    :tool-result
     :content (truncate
               (str "[" tool-name "] " (or content "OK"))
               max-node-content-chars)
     :turn    turn
     :meta    {:tool tool-name}}))

;; =============================================================================
;; Tool Dispatch
;; =============================================================================

(def ^:private tool-extractors
  "Map of tool names to their extraction functions."
  {"read_file"  extract-read-file
   "grep"       extract-grep
   "glob_files" extract-glob
   "bash"       extract-bash
   "file_write" extract-file-write})

;; =============================================================================
;; Contract schemas (malli) — every one generates
;; =============================================================================

(def ^:private ToolName
  "A tool name; the generator draws every tool with its own extractor plus
   one that falls to the generic one."
  [:string {:gen/elements ["read_file" "grep" "glob_files" "bash" "file_write" "memory"]}])

(def ^:private ToolArgMap
  "Parsed tool arguments."
  [:map
   [:path {:optional true} [:maybe [:string {:gen/elements ["src/a.clj" "/tmp/b.md"]}]]]
   [:pattern {:optional true} [:maybe [:string {:gen/elements ["defn" "*.clj"]}]]]
   [:command {:optional true} [:maybe [:string {:gen/elements ["ls -la" "git status"]}]]]
   [:file_path {:optional true} [:maybe [:string {:gen/elements ["out.txt"]}]]]])

(def ^:private ToolArgs
  "Tool arguments as a JSON string or an already-parsed map."
  [:maybe [:or
           ToolArgMap
           [:string {:gen/elements ["" "{\"path\":\"src/x.clj\"}" "not json"]}]]])

(def ^:private ToolCall
  "An OpenAI-format tool call as the loop hands it over. The generator always
   names a tool, so every extractor branch is reached; the contract itself
   keeps every key optional."
  [:maybe [:map {:gen/schema [:map
                              [:id :string]
                              [:function [:map
                                          [:name ToolName]
                                          [:arguments ToolArgs]]]]}
           [:id {:optional true} [:maybe :string]]
           [:function {:optional true}
            [:maybe [:map
                     [:name {:optional true} [:maybe ToolName]]
                     [:arguments {:optional true} ToolArgs]]]]]])

(def ^:private ToolResult
  "A :tool role message (or nil when the call has no result)."
  [:maybe [:map
           [:tool_call_id {:optional true} [:maybe :string]]
           [:content {:optional true}
            [:maybe [:string {:gen/elements ["" "one line" "a\nb\nc"
                                             "x\ny\nz\n1\n2\n3\n4\n5\n6\n7\n8\n9"]}]]]]])

(def ^:private Turn :int)

(def ^:private ExtractedNode
  "A node map as the extractors build it, before the store assigns an id."
  [:map
   [:type kgschema/NodeType]
   [:content :string]
   [:turn :int]
   [:meta :map]])

(defn extract-tool-node
  "Extract a KG node from a tool call + result pair.

   Arguments:
     tool-call   — {:id \"...\" :function {:name \"...\" :arguments \"...\"}}
     tool-result — {:role \"tool\" :tool_call_id \"...\" :content \"...\"}
     turn        — Integer turn number

   Returns a node map (without :id — store assigns that)."
  [tool-call tool-result turn]
  (let [tool-name  (get-in tool-call [:function :name])
        extractor  (get tool-extractors tool-name extract-generic-tool)]
    (extractor tool-call tool-result turn)))

(m/=> extract-tool-node [:=> [:cat ToolCall ToolResult Turn] ExtractedNode])

;; =============================================================================
;; Reasoning Extraction
;; =============================================================================

(defn extract-reasoning-node
  "Extract a :reasoning node from the LLM's assistant content.

   Only creates a node if there's substantive content (not empty/whitespace).
   Truncates to max-reasoning-chars.

   Arguments:
     content — String from assistant message :content
     turn    — Integer turn number

   Returns a node map or nil."
  [content turn]
  (when-not (str/blank? content)
    {:type    :reasoning
     :content (truncate content max-reasoning-chars)
     :turn    turn
     :meta    {:source :assistant}}))

(m/=> extract-reasoning-node
  [:=> [:cat [:maybe [:string {:gen/elements ["" "   " "I found the bug in foo.clj"]}]] Turn]
   [:maybe ExtractedNode]])

;; =============================================================================
;; Turn Extraction (Main Entry Point)
;; =============================================================================

(defn extract-turn
  "Extract all KG nodes from a complete turn.

   A turn consists of:
   - LLM response (with optional tool_calls + content)
   - Tool results (from executing tool_calls)

   Arguments:
     response     — LLM response map {:content, :tool_calls, ...}
     tool-results — Vector of tool result messages [{:role \"tool\" ...}]
     turn         — Integer turn number

   Returns a vector of node maps ready for store/add-node!."
  [response tool-results turn]
  (let [;; Extract reasoning from LLM content
        reasoning    (extract-reasoning-node (:content response) turn)

        ;; Match tool_calls with their results and extract nodes
        tool-calls   (or (:tool_calls response) [])
        result-by-id (into {}
                           (map (fn [r] [(:tool_call_id r) r]))
                           tool-results)
        tool-nodes   (mapv (fn [tc]
                             (let [result (get result-by-id (:id tc))]
                               (extract-tool-node tc result turn)))
                           tool-calls)]
    ;; Combine all nodes (reasoning first, then tool results)
    (cond-> (vec tool-nodes)
      reasoning (conj reasoning))))

(m/=> extract-turn
  [:=> [:cat
        [:maybe [:map
                 [:content {:optional true} [:maybe :string]]
                 [:tool_calls {:optional true} [:maybe [:sequential ToolCall]]]]]
        [:maybe [:sequential ToolResult]]
        Turn]
   [:vector ExtractedNode]])
