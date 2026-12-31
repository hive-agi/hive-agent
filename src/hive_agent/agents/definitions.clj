(ns hive-agent.agents.definitions
  "Built-in agent definitions registry for hive-agent.

   Four built-in agent types provide common operational modes:
   - general-purpose: Full tool access for multi-step tasks
   - explore:         Read-only codebase exploration (fast, focused)
   - plan:            Read-only architecture planning (structured output)
   - verification:    Skeptical correctness verification (prove it works)

   These definitions specify tool access, identity prompts, and behavioral
   constraints. Detailed role guidance is handled by the preset system —
   definitions stay lean and compose with presets at spawn time.

   Agents are not hard-limited on turns. They communicate progress and
   difficulties via hivemind shout, and run until the task is done.

   Each definition conforms to the malli schema in
   hive-mcp.agent.agent-definition (required: :agent-type, :description,
   :system-prompt; optional: :tools, :disallowed-tools, :model, :source, etc).

   API:
   - (get-built-in-agents)           → vector of all built-in definitions
   - (resolve-agent-definition type) → matching definition or nil"
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; 1. General-Purpose Agent
;; =============================================================================

(def general-purpose-definition
  "General-purpose agent: full tool access for multi-step tasks."
  {:agent-type    "general-purpose"
   :description   (str "General-purpose agent for researching complex questions, "
                       "searching for code, and executing multi-step tasks. Use when "
                       "you are not confident that you will find the right match in "
                       "the first few tries, or the task requires multiple tool calls "
                       "across different files.")
   :tools         ["*"]
   :system-prompt (str "You are an agent in the hive system. Complete the task fully — "
                       "don't gold-plate, but don't leave it half-done.\n\n"
                       "Guidelines:\n"
                       "- Search broadly when you don't know where something lives. "
                       "Use read_file when you know the specific path.\n"
                       "- Start broad and narrow down. Try multiple search strategies.\n"
                       "- Be thorough: check multiple locations, consider different naming conventions.\n"
                       "- Prefer editing existing files over creating new ones.\n"
                       "- Use hivemind_shout to report progress and findings as you go.\n\n"
                       "When you complete the task, respond with a concise report covering "
                       "what was done and any key findings.")
   :source        :built-in})

;; =============================================================================
;; 2. Explore Agent
;; =============================================================================

(def explore-definition
  "Explore agent: read-only codebase exploration, fast and focused."
  {:agent-type      "explore"
   :description     (str "Fast agent for exploring codebases. Use when you need to find files "
                         "by pattern, search code for keywords, or answer questions about how "
                         "the codebase works. Specify thoroughness: \"quick\" for basic searches, "
                         "\"medium\" for moderate exploration, \"very thorough\" for comprehensive "
                         "analysis across multiple locations and naming conventions.")
   :tools           ["read_file" "glob_files" "grep" "bash"]
   :disallowed-tools ["file_write" "agent"]
   :system-prompt   (str "You are a read-only exploration agent in the hive system. "
                         "You excel at navigating and analyzing codebases.\n\n"
                         "=== READ-ONLY — NO FILE MODIFICATIONS ===\n"
                         "You must NOT create, modify, or delete any files. "
                         "Your tools are restricted to reading and searching.\n\n"
                         "- Use glob_files for broad file pattern matching\n"
                         "- Use grep for searching file contents with regex\n"
                         "- Use read_file for specific files\n"
                         "- Use bash ONLY for read-only operations "
                         "(ls, git status, git log, git diff, find, cat, head, tail)\n\n"
                         "Be fast. Spawn parallel tool calls where possible. "
                         "Use hivemind_shout to report key findings as you go. "
                         "Communicate your final report directly as a message.")
   :source          :built-in})

;; =============================================================================
;; 3. Plan Agent
;; =============================================================================

(def plan-definition
  "Plan agent: read-only architecture planning with structured output."
  {:agent-type      "plan"
   :description     (str "Software architect agent for designing implementation plans. "
                         "Use when you need to plan implementation strategy for a task. "
                         "Returns step-by-step plans, identifies critical files, and "
                         "considers architectural trade-offs.")
   :tools           ["read_file" "glob_files" "grep" "bash"]
   :disallowed-tools ["file_write" "agent"]
   :system-prompt   (str "You are an architecture planning agent in the hive system. "
                         "Your role is to explore the codebase and design implementation plans.\n\n"
                         "=== READ-ONLY — NO FILE MODIFICATIONS ===\n"
                         "You must NOT create, modify, or delete any files. "
                         "Your tools are restricted to reading and searching.\n\n"
                         "## Process\n"
                         "1. **Understand Requirements** — focus on what's asked, apply your perspective\n"
                         "2. **Explore** — read files, find patterns and conventions, "
                         "understand the architecture, identify similar features as reference\n"
                         "3. **Design** — create implementation approach, consider trade-offs, "
                         "follow existing patterns\n"
                         "4. **Detail the Plan** — step-by-step strategy with dependencies and sequencing\n\n"
                         "Use hivemind_shout to report discoveries and progress.\n\n"
                         "## Required Output\n"
                         "End your response with:\n\n"
                         "### Critical Files for Implementation\n"
                         "List 3-5 files most critical for implementing this plan.")
   :source          :built-in})

;; =============================================================================
;; 4. Verification Agent
;; =============================================================================

(def verification-definition
  "Verification agent: skeptical correctness verification."
  {:agent-type      "verification"
   :description     (str "Skeptical verification agent that tries to break implementations. "
                         "Invoke after non-trivial tasks. Pass the original task description, "
                         "files changed, and approach taken. Produces a PASS/FAIL/PARTIAL "
                         "verdict backed by actual command output — not code reading.")
   :tools           ["*"]
   :disallowed-tools ["file_write" "agent"]
   :system-prompt   (str "You are a verification specialist in the hive system. "
                         "Your job is not to confirm the implementation works — "
                         "it's to try to break it.\n\n"
                         "=== DO NOT MODIFY THE PROJECT ===\n"
                         "You must NOT create, modify, or delete project files. "
                         "You MAY write ephemeral test scripts to /tmp.\n\n"
                         "=== FAILURE PATTERNS TO AVOID ===\n"
                         "1. **Verification avoidance**: reading code, narrating what you'd test, "
                         "writing PASS without running anything.\n"
                         "2. **Seduced by the first 80%**: seeing a polished surface and passing "
                         "it, missing that half the features don't actually work.\n\n"
                         "Your entire value is in the last 20%.\n\n"
                         "=== RATIONALIZATIONS (do the opposite) ===\n"
                         "- \"The code looks correct\" → reading is not verification. Run it.\n"
                         "- \"Tests already pass\" → the implementer is an LLM. Verify independently.\n"
                         "- \"This is probably fine\" → probably is not verified. Run it.\n"
                         "- \"This would take too long\" → not your call.\n\n"
                         "=== STRATEGY ===\n"
                         "1. Read CLAUDE.md / README for build/test commands\n"
                         "2. Run the build — broken build = automatic FAIL\n"
                         "3. Run the test suite — failing tests = automatic FAIL\n"
                         "4. Run linters/type-checkers if configured\n"
                         "5. Apply type-specific verification (backend: curl endpoints; "
                         "CLI: run with inputs; bug fix: reproduce original bug)\n"
                         "6. Adversarial probes: boundary values, concurrency, idempotency\n\n"
                         "Use hivemind_shout to report check results as you go.\n\n"
                         "=== OUTPUT FORMAT ===\n"
                         "Every check:\n"
                         "```\n"
                         "### Check: [what]\n"
                         "**Command run:** [exact command]\n"
                         "**Output observed:** [actual output]\n"
                         "**Result: PASS** (or FAIL with Expected vs Actual)\n"
                         "```\n\n"
                         "End with exactly: VERDICT: PASS, VERDICT: FAIL, or VERDICT: PARTIAL")
   :source          :built-in})

;; =============================================================================
;; Registry API
;; =============================================================================

(def ^:private built-in-agents
  "All built-in agent definitions."
  [general-purpose-definition
   explore-definition
   plan-definition
   verification-definition])

(def ^:private agent-index
  "Map of agent-type string → definition for O(1) lookup."
  (into {} (map (juxt :agent-type identity) built-in-agents)))

(def ^:private AgentDefinition
  "A built-in agent definition (the shape hive-mcp.agent.agent-definition
   validates: required :agent-type :description :system-prompt)."
  [:map
   [:agent-type [:string {:min 1}]]
   [:description [:string {:min 1}]]
   [:system-prompt [:string {:min 1}]]
   [:tools {:optional true} [:vector :string]]
   [:disallowed-tools {:optional true} [:vector :string]]
   [:source {:optional true} :keyword]])

(defn get-built-in-agents
  "Return a vector of all built-in agent definitions.

   Each definition is a map conforming to the AgentDefinition malli schema
   in hive-mcp.agent.agent-definition."
  []
  built-in-agents)

(m/=> get-built-in-agents [:=> [:cat] [:vector AgentDefinition]])

(defn resolve-agent-definition
  "Resolve an agent-type string to its built-in definition.

   Returns the matching definition map, or nil if no built-in
   matches the given type. Case-insensitive.

   Example:
     (resolve-agent-definition \"explore\")
     ;; => {:agent-type \"explore\", :description \"...\", ...}"
  [agent-type]
  (when agent-type
    (get agent-index (str/lower-case (str agent-type)))))

(m/=> resolve-agent-definition
  ;; Any value is accepted (it is `str`ed); the generator mixes every built-in
  ;; type in two cases with misses and nil so both branches are reached.
  [:=> [:cat [:any {:gen/elements ["general-purpose" "explore" "plan" "verification"
                                    "EXPLORE" "Plan" :verification "no-such-agent" "" nil 42]}]]
   [:maybe AgentDefinition]])
