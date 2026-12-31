(ns hive-agent.context.core
  "V1 context builder for agentic loops.

   Builds system prompts from: preset content + memory context + task.
   Queries hive-mcp memory for axioms/conventions scoped to project.
   Token budget awareness: estimates ~4 chars/token, truncates oldest.
   Returns OpenRouter messages format: [{:role \"system\" :content \"...\"}]

   V2 adds domain priming via seed-based knowledge resolution."
  (:require [clojure.string :as str]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const chars-per-token
  "Rough estimate: 1 token ≈ 4 characters for English text."
  4)

(def ^:const memory-query-limit
  "Max memory entries to fetch per type."
  10)

;; =============================================================================
;; Token Budget
;; =============================================================================

(defn estimate-tokens
  "Estimate token count from a string. ~4 chars/token for English."
  [s]
  (if (str/blank? s)
    0
    (long (Math/ceil (/ (count s) (double chars-per-token))))))

(defn truncate-to-budget
  "Truncate string to fit within token budget.
   Cuts at char boundary (budget * chars-per-token)."
  [s token-budget]
  (let [max-chars (* token-budget chars-per-token)]
    (if (<= (count s) max-chars)
      s
      (subs s 0 max-chars))))

;; =============================================================================
;; Memory Integration (via requiring-resolve)
;; =============================================================================

(defn- try-query-memory
  "Query hive-mcp memory for entries scoped to project, through the host's
   live vector-db facade (hive-mcp.vectordb.facade/query-entries, the same
   query the primer uses: hive-agent.context.primer/memory-query-sym).
   Uses requiring-resolve for graceful fallback when hive-mcp is not on classpath.
   Returns seq of {:content \"...\" :type \"...\" :tags [...]} maps, or empty vec."
  [project-id entry-type]
  (try
    (if-let [query-fn (requiring-resolve 'hive-mcp.vectordb.facade/query-entries)]
      (let [results (query-fn :type (name entry-type)
                              :project-id project-id
                              :limit memory-query-limit)]
        (vec results))
      [])
    (catch Exception _e
      [])))

(defn- fetch-memory-context
  "Fetch axioms and conventions from hive-mcp memory.
   Returns a string with section headers, or empty string."
  [project-id]
  (let [axioms (try-query-memory project-id :axiom)
        conventions (try-query-memory project-id :convention)
        sections (cond-> []
                   (seq axioms)
                   (conj (str "## Axioms\n"
                              (str/join "\n" (map :content axioms))))
                   (seq conventions)
                   (conj (str "## Conventions\n"
                              (str/join "\n" (map :content conventions)))))]
    (if (seq sections)
      (str/join "\n\n" sections)
      "")))

;; =============================================================================
;; Context Builder
;; =============================================================================

(defn- try-prime-context
  "Attempt to prime context via hive-agent.kg.priming.
   Returns primed markdown string, or empty string on failure."
  [task seeds project-id]
  (try
    (when-let [prime-fn (requiring-resolve 'hive-agent.kg.priming/prime-context)]
      (let [result (prime-fn {:task task
                              :seeds seeds
                              :project-id project-id
                              :token-budget 1500})]
        (if (str/blank? result) "" result)))
    (catch Exception _e "")))

(defn- tool-names-section
  "The working directory and the authoritative tool list: the part of the
   tool-reality suffix that holds whatever the role. Empty string when
   neither is known. With `name-prefixes?` false the closing line does not
   cite the mcp__hive__* style prefixes as examples: a preset that went
   through sanitize-preset-for-openrouter no longer holds them, so the line
   must not point at text that is not there."
  ([cwd tool-names] (tool-names-section cwd tool-names true))
  ([cwd tool-names name-prefixes?]
   (str (when cwd
          (str "## Working Directory\n"
               "Your working directory is: " cwd "\n"
               "Use ABSOLUTE paths based on this directory for all file operations.\n\n"))
        (when (seq tool-names)
          (str "## Available Tools (Authoritative)\n"
               "Your tools are: " (str/join ", " (sort tool-names)) "\n"
               "Use EXACTLY these names in tool calls. Ignore any other tool names "
               (when name-prefixes? "(like mcp__hive__*, mcp__clojure-mcp-emacs__*, etc.) ")
               "mentioned elsewhere "
               "in this prompt — those are for a different runtime and will NOT work here.\n\n")))))

(defn- tool-reality-suffix
  "Tool instructions that MUST appear in every system prompt.
   Lists ACTUAL tool names available (not MCP-namespaced variants).

   Prevents the 'endless exploration' bug where models call read_file/grep/bash
   200+ times but never call file_write because the preset mentions mcp__hive__*
   tool names that don't exist in the OpenRouter tool set.

   v0.8.0: Always appended, even when preset-content is provided."
  [cwd tool-names]
  (str (tool-names-section cwd tool-names)
       "## Critical: Produce File Changes\n"
       "- Use `file_write` to create or modify files — this is your PRIMARY output\n"
       "- Use `read_file` to examine existing code BEFORE making changes\n"
       "- Use `bash` for shell commands (git, build, test, etc.)\n"
       "- Do NOT just explore endlessly — implement the requested changes\n"
       "- Produce concrete file modifications as your deliverable\n"
       "- When done, summarize what files you changed and why\n"))

(defn- sanitize-preset-for-openrouter
  "Strip MCP-namespaced tool prefixes from preset content.
   Claude CLI presets reference tools as mcp__hive__read_file etc.,
   but OpenRouter headless lings have plain names: read_file, file_write.
   Also strips clojure-mcp-emacs and claude-context prefixes."
  [content]
  (-> content
      (str/replace #"mcp__hive__" "")
      (str/replace #"mcp__clojure-mcp-emacs__" "")
      (str/replace #"mcp__claude-context__" "")))

(defn- default-system-prompt
  "Generate a default system prompt when no preset-content is provided.
   Ensures the model has role definition, CWD awareness, available tools,
   and explicit instructions to produce file changes — not just explore.

   Without this, headless OpenRouter lings receive NO system message and
   default to endless exploration behavior (read/grep/bash loops with
   zero file_write calls)."
  [cwd tool-names]
  (str "You are an autonomous coding agent that implements changes to codebases.\n\n"
       (tool-reality-suffix cwd tool-names)))

(defn build-context
  "Build OpenRouter messages from task + preset + memory context.

   Arguments (map):
     :task           - Task description string (required)
     :preset-content - System prompt preset string (optional)
     :project-id     - Project ID for memory scoping (optional)
     :token-budget   - Max tokens for system message (default 8000)
     :seeds          - Domain topic seeds for context priming (optional)
     :cwd            - Working directory for CWD-aware system prompt (optional)
     :tool-names     - Set of available tool names for default prompt (optional)

   Returns vector of message maps:
     [{:role \"system\" :content \"...\"}
      {:role \"user\"   :content \"<task>\"}]

   Token budget applies to the system message only.
   If total system content exceeds budget, memory context is truncated first,
   then preset content. Task message is never truncated.

   v0.8.0: Tool reality suffix is ALWAYS appended — even when preset-content
   is provided. Presets loaded from .md files use mcp__hive__* tool names
   which don't match the actual OpenRouter tool names (read_file, file_write).
   The suffix lists actual tools authoritatively and instructs the model to
   use file_write as its primary output. This fixes the 'endless exploration'
   bug where models make 200+ read/grep/bash calls with zero file_write."
  [{:keys [task preset-content project-id token-budget seeds cwd tool-names]
    :or {token-budget 8000}}]
  {:pre [(some? task)]}
  (let [;; Step 1: Gather memory context (best-effort)
        memory-ctx (if project-id
                     (fetch-memory-context project-id)
                     "")
        ;; Step 1b: Domain priming (when seeds provided)
        primed-ctx (if (seq seeds)
                     (try-prime-context task seeds project-id)
                     "")
        ;; Step 1c: Build effective preset
        ;; When preset-content is provided, sanitize MCP-prefixed tool names
        ;; AND append tool-reality-suffix so the model knows the actual tools.
        ;; When no preset, generate full default system prompt.
        tool-suffix (when (seq tool-names)
                      (tool-reality-suffix cwd tool-names))
        effective-preset (cond
                           (str/blank? preset-content)
                           (default-system-prompt cwd tool-names)

                           ;; Has preset-content: sanitize + append tool instructions
                           tool-suffix
                           (str (sanitize-preset-for-openrouter preset-content)
                                "\n\n---\n\n" tool-suffix)

                           :else
                           preset-content)
        ;; Step 2: Assemble system prompt sections
        sections (cond-> []
                   (not (str/blank? effective-preset))
                   (conj effective-preset)
                   (not (str/blank? primed-ctx))
                   (conj primed-ctx)
                   (not (str/blank? memory-ctx))
                   (conj (str "# Project Context\n\n" memory-ctx)))
        system-raw (str/join "\n\n---\n\n" sections)
        ;; Step 3: Apply token budget to system message
        system-content (if (str/blank? system-raw)
                         ""
                         (truncate-to-budget system-raw token-budget))
        ;; Step 4: Build messages vector
        messages (cond-> []
                   (not (str/blank? system-content))
                   (conj {:role "system" :content system-content})
                   true
                   (conj {:role "user" :content task}))]
    messages))

(def default-preset-max-chars
  "Characters of preset text a bb-ling run sends before it is cut: the other
   loop's default system budget (build-context, 8000 tokens) at
   chars-per-token. A lean preset set (ling + saa, about 29k) passes whole."
  (* 8000 chars-per-token))

(defn cap-preset-text
  "`text` cut to `max-chars` characters, followed by one marker line naming
   how much was sent and the config key that bounds it. `text` unchanged
   when it fits, or when max-chars is nil or not positive (no cap). Never
   splits a surrogate pair. Pure."
  [text max-chars]
  (if (and max-chars (pos? max-chars) (> (count text) max-chars))
    (let [end (cond-> (long max-chars)
                (Character/isHighSurrogate (.charAt ^String text (dec (long max-chars)))) dec)]
      (str (subs text 0 end)
           "\n\n[PRESET CUT: " end " of " (count text) " characters sent; the rest was dropped "
           "by the bound [:services :agent :preset-max-chars].]"))
    text))

(defn preset-system-message
  "The system message a bb-ling run starts with: the spawn's preset text,
   sanitized of MCP-namespaced tool prefixes and cut to `max-chars`
   (cap-preset-text; nil = default-preset-max-chars, 0 = no cap), followed by
   the working directory and the authoritative tool list (the role-neutral
   half of the tool-reality suffix `build-context` appends), which is never
   cut. nil when the preset is blank, so a spawn without a preset sends no
   system message at all.

   The message carries metadata {:preset-chars n :cut? bool :chars total}:
   the size of the sanitized preset before the cut, whether it was cut, and
   the length of the content sent. Metadata leaves equality and the bytes
   sent untouched.

   The text depends only on the spawn (preset, cwd, tool set), never on the
   turn, so it is byte-identical on every call and sits in the provider's
   cached prefix. Pure."
  [{:keys [preset-content cwd tool-names max-chars]}]
  (when-not (str/blank? preset-content)
    (let [tools   (tool-names-section cwd tool-names false)
          preset  (str/trim (sanitize-preset-for-openrouter preset-content))
          capped  (cap-preset-text preset (if (some? max-chars) max-chars default-preset-max-chars))
          content (cond-> capped
                    (not (str/blank? tools)) (str "\n\n---\n\n" (str/trim tools)))]
      (with-meta {:role "system" :content content}
        {:preset-chars (count preset)
         :cut?         (not= capped preset)
         :chars        (count content)}))))
