(ns hive-agent.kg.reconstructor
  "Reconstruct compressed context from KG for the next agent turn.

   This is the 'reconstruct' phase of the KG-Compression FSM.
   Instead of sending the entire conversation history, we traverse
   the KG and build a compact context within a token budget.

   ## Reconstruction Algorithm

   1. Collect relevant nodes from KG (excluding superseded)
   2. Prioritize by type and recency:
      - File states (latest per path) — highest priority
      - Recent decisions
      - Recent findings/reasoning
      - Search results
      - Command results
   3. Build sections within token budget
   4. Format as OpenRouter messages

   ## Token Budget Allocation (default 6000 tokens)

   | Section          | Budget % | Priority |
   |------------------|----------|----------|
   | System prompt    | 25%      | Fixed    |
   | File states      | 30%      | High     |
   | Reasoning chain  | 25%      | Medium   |
   | Tool summaries   | 15%      | Low      |
   | Task reminder    | 5%       | Fixed    |

   ## Compression Ratio

   Raw history for 10 turns with tool calls: ~40K tokens
   KG-reconstructed context: ~6K tokens (constant)
   Compression: ~7x at 10 turns, ~20x at 30 turns

   ## Structure (CPPB)

   This namespace is the Boundary: it orchestrates the per-section builders
   and assembles the final message vector. The collaborating strata live in:
   - budget   — token-budget constants + per-section allocation
   - sections — KG-node collection + budget-bounded text rendering
   - window   — sliding window over the raw transcript (weak-model hedge)"
  (:require [clojure.string :as str]
            [hive-agent.kg.store :as store]
            [hive-agent.context.core :as context]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.kg.reconstructor.budget :as budget]
            [hive-agent.kg.reconstructor.sections :as sections]
            [hive-agent.kg.reconstructor.window :as window]
            [hive-agent.todo.block :as todo-block]
            [malli.core :as m]
            [hive-agent.kg.protocols]))

(defn- emit-compaction-repaired!
  "Best-effort emit of :kg/compaction-repaired via the loop bridge. Resolved
   lazily so the reconstructor stays decoupled from the event system; a missing
   handler never blocks reconstruction."
  [payload]
  (try
    (when-let [f (requiring-resolve 'hive-agent.loop.events.bridge/kg-compaction-repaired!)]
      (f payload))
    (catch Throwable _ nil)))

;; =============================================================================
;; Main Reconstruction
;; =============================================================================

(defn reconstruct-context
  "Reconstruct compressed context from KG for the next LLM turn.

   Arguments:
     kg-store       — Atom from kg.store/create-store
     opts           — Map with:
       :task           — Original task string (required)
       :preset-content — System prompt preset (optional)
       :token-budget   — Total token budget (default 6000)
       :turn           — Current turn number (for logging)
       :todos          — The run's TodoItems (optional). Rendered by
                         hive-agent.todo.block into the [TODO state] block
                         of the volatile system message, VERBATIM: outside
                         every section budget, never summarized, never
                         KG-compressed (EPOCH-T5). Nil or empty: no block.

   Returns:
     Vector of OpenRouter messages:
     [{:role \"system\" :content \"# Instructions ... # TASK ...\"
       :cache/stable true}
      {:role \"system\" :content \"# KG Status ... file states ... reasoning\"}
      {:role \"user\"   :content \"Continue working on: <task>...\"}]

   The first system message carries `:cache/stable` and MUST be byte-identical
   from turn to turn and epoch to epoch: the preset (truncated to budget) and
   the task, nothing that the KG rewrites.

   The second carries everything reconstruction rebuilds:
   - KG status counters
   - The [TODO state] block, when the run has a TODO list
   - Reconstructed file states
   - Reasoning chain
   - Tool result summaries

   The user message reminds the agent of the task + progress.

   v0.4.0: Optional sliding window over recent raw turns — pass
   `:transcript-store`, `:agent-id`, `:sliding-window-size` to inject the last
   K (assistant, tool_calls, tool_results) triples between the system summary
   and the user reminder. Weak models (qwen, z-ai/glm) loop on identical tool
   calls when pure-KG strips raw history; the window provides short-term
   conversational coherence without abandoning compression for older turns.
   sliding-window-size=0 (or nil) → pure KG behavior (back-compat)."
  [kg-store {:keys [task preset-content token-budget turn todos
                    transcript-store agent-id sliding-window-size]
             :or   {token-budget budget/default-reconstruction-budget}}]
  {:pre [(some? task)]}
  (let [;; Calculate per-section budgets
        system-budget   (budget/tokens-for :system-prompt token-budget)
        file-budget     (budget/tokens-for :file-states token-budget)
        reasoning-budget (budget/tokens-for :reasoning-chain token-budget)
        tool-budget     (budget/tokens-for :tool-summaries token-budget)

        ;; Build sections
        system-section  (if (str/blank? preset-content)
                          ""
                          (str "# Instructions\n"
                               (context/truncate-to-budget
                                preset-content system-budget)
                               "\n"))

        file-section    (sections/build-file-states-section kg-store file-budget)
        reasoning-section (sections/build-reasoning-section kg-store reasoning-budget)
        tool-section    (sections/build-tool-summaries-section kg-store tool-budget)

        ;; The TODO list is continuity, not narrative: rendered as is, outside
        ;; every section budget, so no pressure on the narrative can shorten it.
        todo-section    (todo-block/render todos)

        ;; Assemble system content
        stats           (store/store-stats kg-store)
        progress-note   (str "\n---\n"
                             "# KG Status: " (:total-nodes stats) " nodes, "
                             (:turns-compressed stats) " turns compressed, "
                             "turn " (or turn "?") "\n")

        stable-content  (str/join "\n"
                                  (remove str/blank?
                                          [system-section
                                           (str "# TASK\n" task "\n")]))

        volatile-content (str/join "\n"
                                   (remove str/blank?
                                           [progress-note
                                            todo-section
                                            file-section
                                            reasoning-section
                                            tool-section]))

        ;; v0.4.0: sliding window over recent raw turns (weak-model hedge)
        sliding-window  (window/build-sliding-window-messages
                         transcript-store agent-id turn sliding-window-size)

        ;; Build user message with task reminder
        user-content    (str "Continue working on the following task. "
                             "Your KG context above contains your accumulated knowledge "
                             "from previous turns"
                             (when (seq sliding-window)
                               (str "; the last " (count sliding-window)
                                    " raw messages are also shown verbatim for short-term coherence"))
                             ".\n\nTASK: " task)]

    ;; Build the array: [stable system, volatile system, ...window, reminder].
    ;; Block one MUST stay byte-identical across epochs — it carries its own
    ;; cache breakpoint, and the volatile block behind it is rewritten at every
    ;; boundary.
    ;;
    ;; The sliding window can carry orphan/dangling tool pairs (turn-cutoff
    ;; splits a tool_use/tool_result across the boundary). Normalize is the
    ;; verifier that an unbalanced array NEVER leaves reconstruction — Anthropic
    ;; 400s on it. Repairs are surfaced via :kg/compaction-repaired, not silent.
    (let [assembled (-> []
                        (cond-> (not (str/blank? stable-content))
                          (conj {:role         "system"
                                 :content      stable-content
                                 :cache/stable true}))
                        (cond-> (not (str/blank? volatile-content))
                          (conj {:role "system" :content volatile-content}))
                        (into sliding-window)
                        (conj {:role "user" :content user-content}))
          {:keys [messages repaired? diagnosis]} (mi/normalize-with-report assembled)]
      (when repaired?
        (emit-compaction-repaired! {:agent-id agent-id :turn turn :diagnosis diagnosis}))
      messages)))

(def ^:private KgStore
  "A conversational KG store as hive-agent.kg.store accepts it."
  [:fn {:error/message "an IConversationalKGStore or a legacy store atom"
        :gen/schema    :nil
        :gen/fmap      (fn [_] (store/create-store))}
   #(or (satisfies? hive-agent.kg.protocols/IConversationalKGStore %)
        (instance? clojure.lang.IAtom %))])

(def ^:private ChatMessage
  "A chat message as the loop sends it to the LLM."
  [:map [:role :string] [:content {:optional true} :any]])

(m/=> reconstruct-context
  [:=> [:cat KgStore
        [:map
         [:task :string]
         [:preset-content {:optional true} [:maybe :string]]
         [:token-budget {:optional true} [:int {:min 0 :max 100000}]]
         [:turn {:optional true} [:maybe :int]]
         [:todos {:optional true} :any]
         [:transcript-store {:optional true} :any]
         [:agent-id {:optional true} :any]
         [:sliding-window-size {:optional true} [:maybe :int]]]]
   [:vector ChatMessage]])

;; =============================================================================
;; Compression Stats
;; =============================================================================

(defn compression-stats
  "Calculate compression statistics.

   Arguments:
     raw-messages    — The original message history (what v0.2.0 would send)
     reconstructed   — The KG-reconstructed messages

   Returns map with compression metrics."
  [raw-messages reconstructed]
  (let [raw-tokens  (->> raw-messages
                         (map :content)
                         (map str)
                         (map context/estimate-tokens)
                         (reduce +))
        comp-tokens (->> reconstructed
                         (map :content)
                         (map str)
                         (map context/estimate-tokens)
                         (reduce +))
        ratio       (if (pos? comp-tokens)
                      (double (/ raw-tokens comp-tokens))
                      0.0)]
    {:raw-tokens        raw-tokens
     :compressed-tokens comp-tokens
     :compression-ratio ratio
     :tokens-saved      (- raw-tokens comp-tokens)}))

(m/=> compression-stats
  [:=> [:cat [:sequential [:map [:content {:optional true} :any]]]
        [:sequential [:map [:content {:optional true} :any]]]]
   [:map
    [:raw-tokens :int]
    [:compressed-tokens :int]
    [:compression-ratio double?]
    [:tokens-saved :int]]])
