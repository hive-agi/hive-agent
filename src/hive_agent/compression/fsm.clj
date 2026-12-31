(ns hive-agent.compression.fsm
  "KG-Compression FSM — runs between every Q/A turn in the agent loop.

   States: ::extract → ::store → ::reconstruct → [::propose-edges] → ::ready → ::end

   - ::extract        — Parse LLM response + tool results into structured nodes
   - ::store          — Add extracted nodes to per-agent KG store
   - ::reconstruct    — Build fresh context from KG (constant-size)
   - ::propose-edges  — Detect patterns and propose edges to global KG (every 5 turns)
   - ::ready          — Context assembled, return to agent loop

   ## Integration with hive-events FSM engine

   This FSM is compiled once and run after every agent turn.
   Handlers are pure functions of (resources, data) → new-data.
   FX effects can be declared for logging/metrics but are optional.

   ## Resources (injected at run time)

   {:kg-store       — atom from kg.store/create-store
    :preset-content — system prompt preset string
    :task           — original task string
    :token-budget   — reconstruction token budget}

   ## Data (flows through FSM states)

   {:response     — LLM response from current turn
    :tool-results — vector of tool result messages
    :turn         — current turn number
    :messages     — raw message history (for v0.2.0 fallback)
    ;; Added by handlers:
    :extracted-nodes — vector of node maps (from extract)
    :stored-ids      — vector of node IDs (from store)
    :reconstructed   — vector of messages (from reconstruct)}"
  (:require [hive.events.fsm :as fsm]
            [hive-agent.kg.store :as store]
            [hive-agent.kg.extractor :as extractor]
            [hive-agent.kg.reconstructor :as reconstructor]
            [hive-agent.kg.edge-proposals :as edge-proposals]
            [basic-tools-mcp.todo-core :as todo]
            [taoensso.timbre :as log]
            [clojure.string :as str]
            [clojure.data.json :as json]))

;; =============================================================================
;; FSM State Handlers
;; =============================================================================

(defn extract-handler
  "Parse LLM response + tool results into structured KG nodes.

   Reads from data:
     :response, :tool-results, :turn

   Produces:
     :extracted-nodes — vector of node maps"
  [_resources {:keys [response tool-results turn] :as data}]
  (let [nodes (extractor/extract-turn response tool-results turn)]
    (assoc data :extracted-nodes nodes)))

(defn- link-superseded-file-state!
  "Create a :supersedes edge between a new file-state node and its predecessor.

   Parameters:
     kg-store      — atom from kg.store/create-store
     node-id       — ID of the new file-state node
     node          — the new node map (must be :file-state type)
     existing-files — map of path -> latest file-state node for existing files

   Returns nil (creates edge as side effect)"
  [kg-store node-id node existing-files]
  (when (= :file-state (:type node))
    (when-let [old-node (get existing-files (get-in node [:meta :path]))]
      (store/add-edge! kg-store node-id (:id old-node) :supersedes))))

(defn- store-node-and-link!
  "Store a single node and create supersedes edges for file states.

   Parameters:
     kg-store       — atom from kg.store/create-store
     node           — the node map to store
     turn           — current turn number
     existing-files — map of path -> latest file-state node for existing files

   Returns the new node ID"
  [kg-store node turn existing-files]
  (let [node-id (store/add-node! kg-store
                                 (:type node)
                                 (:content node)
                                 turn
                                 (:meta node))]
    (link-superseded-file-state! kg-store node-id node existing-files)
    node-id))

(defn store-handler
  "Add extracted nodes to the per-agent KG store.
   Creates supersedes edges for updated file states.

   Reads from data:
     :extracted-nodes, :turn

   Reads from resources:
     :kg-store

   Produces:
     :stored-ids — vector of stored node IDs"
  [{:keys [kg-store]} {:keys [extracted-nodes turn] :as data}]
  (let [existing-files (store/get-latest-file-states kg-store)
        stored-ids (mapv #(store-node-and-link! kg-store % turn existing-files)
                         extracted-nodes)]
    (store/mark-turn-compressed! kg-store)
    (assoc data :stored-ids stored-ids)))

(defn read-todos
  "The TODO list the reconstructed context must carry verbatim (EPOCH-T5).

   `resources` may hand the list in directly as :todos (a test, or a caller
   that already holds it). Otherwise it is read from the ITodoStore in
   :todo-store (default: the process-wide store) for :agent-id. No agent id
   and no explicit list: nil. A store that throws reads as no list, with a
   warning: continuity is best-effort here, reconstruction itself must never
   fail on it."
  [{:keys [todos todo-store agent-id]}]
  (cond
    (some? todos) todos
    (nil? agent-id) nil
    :else (try
            (not-empty (todo/get-todos (or todo-store (todo/default-store))
                                       agent-id))
            (catch Throwable t
              (log/warn t "[todo-verbatim] TODO list unreadable at reconstruction"
                        {:agent-id agent-id})
              nil))))

(defn reconstruct-handler
  "Build fresh compressed context from KG.
   This is where the magic happens — context stays constant size.

   Reads from resources:
     :kg-store, :preset-content, :task, :token-budget
     :todos / :todo-store + :agent-id — the TODO list, injected VERBATIM as the
       [TODO state] block (see read-todos and hive-agent.todo.block); never
       passed through the KG or any budget

   Reads from data:
     :turn

   Produces:
     :reconstructed — vector of OpenRouter messages (constant size)"
  [{:keys [kg-store task preset-content token-budget
           transcript-store agent-id sliding-window-size] :as resources}
   {:keys [turn] :as data}]
  (let [messages (reconstructor/reconstruct-context
                  kg-store
                  {:task                 task
                   :preset-content       preset-content
                   :token-budget         (or token-budget 6000)
                   :turn                 turn
                   :todos                (read-todos resources)
                   :transcript-store     transcript-store
                   :agent-id             agent-id
                   :sliding-window-size  sliding-window-size})]
    (assoc data :reconstructed messages)))

(defn ready-handler
  "Final state — context is assembled. Just pass through.
   The :reconstructed key in data contains the messages for the next turn."
  [_resources data]
  data)

;; =============================================================================
;; Checklist: what a compaction writes down before it drops messages
;; =============================================================================

(def checklist-sections
  "What must survive a compaction, in the order the note lists it. `:ask` is the
   line a model is given when a model writes the note."
  [{:id :files      :title "Files"
    :ask "every file path read or changed that still matters, and which of the two"}
   {:id :decisions  :title "Decisions"
    :ask "what was decided or ruled out, and why"}
   {:id :errors     :title "Errors seen (may be fixed since)"
    :ask "error messages, quoted exactly"}
   {:id :signatures :title "Signatures"
    :ask "functions and types in play, with their exact signatures"}
   {:id :tests      :title "Tests"
    :ask "test commands that were run and their last result"}
   {:id :open-tasks :title "Open tasks"
    :ask "what is not done yet, and the next step"}])

(def checklist-prompt
  "The instruction for a model that writes the note instead of `checklist`."
  (str "The messages below are about to be dropped from the context. Write down what the "
       "work still needs, under exactly these headings:\n"
       (str/join "\n" (map (fn [{:keys [title ask]}] (str "## " title ": " ask)) checklist-sections))
       "\nQuote paths, errors and signatures verbatim. Leave out a heading with nothing under "
       "it. Never state anything the messages do not show."))

(def checklist-items "Items kept per section, the newest." 15)

(def checklist-item-chars "Characters kept of one item." 240)

(def ^:private search-tool-re #"(?i)grep|glob|search|find")
(def ^:private read-tool-re #"(?i)read|grep|glob|search|find")
(def ^:private change-tool-re #"(?i)write|edit|insert|delete|replace|create|patch")
(def ^:private decision-re
  #"(?i)\b(decid\w*|chose|because|instead of|root cause|ruled out|the fix is|turns out|confirmed)\b")
(def ^:private zero-count-re #"(?i)\b0 (errors?|failures?|failed)\b")
(def ^:private error-re
  #"(?i)\b(errors?|failed|failures?|exception|panic|fatal|traceback|not found|refused|denied)\b")
(def ^:private signature-re
  #"(?m)^[ \t]*(\((?:defn-?|defmacro|defmulti|defprotocol|defrecord)\s+[^\s()]+(?:\s+\[[^\]\n]*\])?|(?:(?:export|pub|async|public|private|static)\s+)*(?:func|def|fn|function|class|interface|trait|struct)\s+[^\n{;]{1,200})")
(def ^:private test-command-re
  #"(?i)\b(run-tests|pytest|jest|vitest|rspec|kaocha|ctest|phpunit)\b|\b(go|cargo|npm|yarn|pnpm|mvn|gradle|make|bb|lein|mix|dotnet)\s+(run\s+)?\S*test")
(def ^:private test-verdict-re
  #"(?i)\d+\s+(passed|failed|failures?|errors?)\b|^(ok|fail|pass|passed|failed)\b|test result")
(def ^:private open-task-re
  #"(?i)^\s*[-*]\s*\[ \]|\bTODO\b|\bnext( steps?)?:|\b(still (need|have) to|not yet|left to do)\b")

(defn message-role
  "The role of a message as a string, whether it was a keyword or a string."
  [m]
  (some-> (:role m) name))

(defn exchanges
  "`messages` as whole exchanges: each starts at a message that is not a tool
   result and carries the results that follow it, so a cut between two exchanges
   never parts a call from its result. A result before any call is dropped, as
   the wire would reject it."
  [messages]
  (reduce (fn [out m]
            (cond
              (not= "tool" (message-role m)) (conj out [m])
              (seq out)                      (conj (pop out) (conj (peek out) m))
              :else                          out))
          [] messages))

(defn- call-args [tool-call]
  (let [raw    (get-in tool-call [:function :arguments])
        parsed (if (string? raw)
                 (try (json/read-str raw :key-fn keyword) (catch Exception _ nil))
                 raw)]
    (if (map? parsed) parsed {})))

(defn- tool-events
  "Every tool call of `messages` with its result, in order. Results are matched
   inside their exchange: some providers reuse call ids from turn to turn."
  [messages]
  (for [[head & results] (exchanges messages)
        call             (:tool_calls head)]
    {:tool   (str (get-in call [:function :name]))
     :args   (call-args call)
     :result (str (some #(when (= (:id call) (:tool_call_id %)) (:content %)) results))}))

(defn- said
  "The lines the assistant wrote in `messages`."
  [messages]
  (->> messages
       (filter #(and (= "assistant" (message-role %)) (string? (:content %))))
       (mapcat (comp str/split-lines :content))))

(defn- file-items [events]
  (let [touched (for [{:keys [tool args]} events
                      :let  [path (some args [:path :file_path :file])]
                      :when (and path (not (re-find search-tool-re tool)))]
                  [(str path) (if (re-find change-tool-re tool) "changed" "read")])
        how     (reduce (fn [m [path verb]] (if (= "changed" (m path)) m (assoc m path verb)))
                        {} touched)]
    (map #(str % " (" (how %) ")") (distinct (map first touched)))))

(defn- error-items [events]
  (for [{:keys [tool result]} events
        :when (not (re-find read-tool-re tool))
        line  (->> (str/split-lines result)
                   (filter #(re-find error-re (str/replace % zero-count-re "")))
                   (take 3))]
    line))

(defn- signature-items
  "Signatures read, then signatures written, so the cap keeps the written ones."
  [events]
  (let [sigs (fn [text] (map second (re-seq signature-re (str text))))]
    (concat (mapcat #(when (re-find #"(?i)read" (:tool %)) (sigs (:result %))) events)
            (mapcat #(mapcat sigs (vals (select-keys (:args %) [:content :new_body :new_string])))
                    events))))

(defn- test-items
  "One item per test command, with the last verdict line of its last run."
  [events]
  (let [runs (for [{:keys [args result]} events
                   :let  [command (str (or (:command args) (:code args)))]
                   :when (re-find test-command-re command)]
               [command (or (last (filter #(re-find test-verdict-re %) (str/split-lines result)))
                            "no verdict line")])
        last-run (into {} runs)]
    (map #(str % " => " (last-run %)) (distinct (map first runs)))))

(defn- tidy-item [s]
  (let [line (str/trim (str/replace (str s) #"\s+" " "))]
    (if (> (count line) checklist-item-chars)
      (str (subs line 0 checklist-item-chars) "...")
      line)))

(defn checklist
  "What `messages` hold for each of `checklist-sections`, as {section-id [item]}.
   Items are copied, not paraphrased; each is one line of at most
   `checklist-item-chars`, at most `checklist-items` per section, the newest
   kept. A heuristic over text: it can miss a decision, it cannot invent one.
   Pure."
  [messages]
  (let [events (tool-events messages)
        lines  (said messages)]
    (update-vals
     {:files      (file-items events)
      :decisions  (filter #(re-find decision-re %) lines)
      :errors     (error-items events)
      :signatures (signature-items events)
      :tests      (test-items events)
      :open-tasks (filter #(re-find open-task-re %) lines)}
     (fn [items]
       (->> items (map tidy-item) (remove str/blank?) distinct (take-last checklist-items) vec)))))

(def compaction-marker
  "How a compaction note opens. A message that opens with it is carried over
   later compactions as it is and is never given to a summary again."
  "[Compaction note]")

(defn compaction-note?
  "Whether `message` is a note written by an earlier compaction."
  [message]
  (and (= "user" (message-role message))
       (string? (:content message))
       (str/starts-with? (:content message) compaction-marker)))

(defn note-message
  "`body` as the note of the compaction at `turn`."
  [turn body]
  {:role    "user"
   :content (str compaction-marker " Written at turn " turn
                 " from the messages dropped here; true as of then.\n\n" body)})

(defn fits?
  "Whether the content of `message` is within `max-tokens`, at four characters a
   token."
  [message max-tokens]
  (<= (quot (count (:content message)) 4) (long max-tokens)))

(defn- render-note
  "The note for `found`, at most `items` lines per section, or nil when empty."
  [turn found items]
  (let [sections (for [{:keys [id title]} checklist-sections
                       :let  [lines (take-last items (found id))]
                       :when (seq lines)]
                   (str "## " title "\n" (str/join "\n" lines)))]
    (when (seq sections)
      (note-message turn (str/join "\n\n" sections)))))

(defn checklist-note
  "The note for the messages `dropped` at `turn`, or nil when they hold nothing
   for it. An item an earlier note of `notes` already lists is left out, except
   a test result, whose latest word must stand last. With `max-tokens`, every
   section keeps fewer of its newest items until the note fits; nil when not even
   one item each does. Pure."
  ([turn dropped notes]
   (checklist-note turn dropped notes Long/MAX_VALUE))
  ([turn dropped notes max-tokens]
   (let [known (into #{} (mapcat (comp str/split-lines :content)) notes)
         lines (into {} (map (fn [[id items]]
                               [id (cond->> (map #(str "- " %) items)
                                     (not= :tests id) (remove known))]))
                     (checklist dropped))]
     (->> (range checklist-items 0 -1)
          (keep #(render-note turn lines %))
          (some #(when (fits? % max-tokens) %))))))

;; =============================================================================
;; FSM Spec
;; =============================================================================

(def kg-compression-spec
  "FSM spec for KG-Compression between agent turns.

   Flow: start → extract → store → reconstruct → [propose-edges] → ready → end
   propose-edges triggers every 5 turns."
  {:fsm {::fsm/start
         {:handler    extract-handler
          :dispatches [[::store (constantly true)]]}

         ::store
         {:handler    store-handler
          :dispatches [[::reconstruct (constantly true)]]}

         ::reconstruct
         {:handler    reconstruct-handler
          :dispatches [[::propose-edges #(zero? (mod (get % :turn 1) 5))]
                       [::ready (constantly true)]]}

         ::propose-edges
         {:handler    edge-proposals/propose-edges-handler
          :dispatches [[::ready (constantly true)]]}

         ::ready
         {:handler    ready-handler
          :dispatches [[::fsm/end (constantly true)]]}}

   :opts {:max-trace 50}})

;; =============================================================================
;; Compiled FSM (singleton — stateless, safe to reuse)
;; =============================================================================

(def compiled-fsm
  "Pre-compiled KG-Compression FSM. Thread-safe for concurrent agents."
  (fsm/compile kg-compression-spec))

;; =============================================================================
;; Public API
;; =============================================================================

(defn compress-turn
  "Run KG-Compression on a single turn. Main entry point.

   Arguments:
     kg-store       — atom from store/create-store
     turn           — current turn number
     response       — LLM response map
     tool-results   — vector of tool result messages
     opts           — {:task, :preset-content, :token-budget, :todos, :todo-store}
                      (:todos / :todo-store feed the verbatim [TODO state]
                      block, see read-todos)

   Returns:
     {:messages      — reconstructed messages for next turn (constant size)
      :stored-ids    — node IDs added to KG this turn
      :node-count    — total nodes in KG
      :compression   — compression stats if raw-messages provided}"
  [kg-store turn response tool-results
   {:keys [task preset-content token-budget raw-messages
           transcript-store agent-id sliding-window-size
           todos todo-store]}]
  (let [resources {:kg-store            kg-store
                   :task                task
                   :preset-content      preset-content
                   :token-budget        (or token-budget 6000)
                   :transcript-store    transcript-store
                   :agent-id            agent-id
                   :sliding-window-size sliding-window-size
                   :todos               todos
                   :todo-store          todo-store}
        data      {:response     response
                   :tool-results tool-results
                   :turn         turn}
        result    (fsm/run compiled-fsm resources {:data data})
        stats     (store/store-stats kg-store)]
    (cond-> {:messages   (:reconstructed result)
             :stored-ids (:stored-ids result)
             :node-count (:total-nodes stats)}
      raw-messages
      (assoc :compression
             (reconstructor/compression-stats
              raw-messages (:reconstructed result))))))
