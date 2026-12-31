(ns hive-agent.todo.derive
  "Auto-derived TODO skeleton from tool-call outcomes (EPOCH-T4).

   The model-driven `todo_write` tool (T3) only helps a model that calls it. A
   weak or non-cooperating model never does, and its run then has no
   continuity skeleton for an epoch rebuild to carry across. This namespace
   projects the tool calls a run already made, and how each ended, into a
   cheap TodoItem list:

     a call that worked  -> a :completed item   \"Ran bash: ls -la\"
     a call that failed  -> an :in_progress item \"Resolve failed edit: a.clj - Error: ...\"
                            (ITodoStore has no blocked status; an unresolved
                            failure is the work in front of the run)

   The list is bounded (`default-max-items`, oldest completed first) and
   deduplicated: one item per [tool label], and a later outcome for the same
   call replaces the earlier one, so a failure that is retried successfully
   reads :completed. A run with nothing in progress gets one trailing
   \"Continue the task\" item, because an all-completed list is cleared by the
   store and would leave no skeleton at all.

   The model wins. The first `todo_write` call in a run marks the state
   `:model-driven?` and `todos` answers nil from then on: a derived list never
   overwrites one the model wrote.

   Stratification: L0 vocabulary, L1 calculations. No I/O, no atoms. The state
   is a fold over turns (`step`), so a loop carries it incrementally and a
   boundary can rebuild it from a transcript. The write is the recorder's
   business (hive-agent.todo.recorder)."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.llm.message :as msg]
            [hive-agent.loop.repeat-break :as rb]))

;; =============================================================================
;; L0: Vocabulary
;; =============================================================================

(def default-max-items
  "Derived entries kept in the list (the trailing continue item not counted)."
  8)

(def model-tool
  "The tool whose first call hands the list to the model."
  "todo_write")

(def ignored-tools
  "Tools that say nothing about task progress: the model's own list, and the
   run-control tools."
  #{model-tool "request_turns" "context_retrieve" "park"})

(def label-keys
  "Argument keys read for a call's label, most telling first."
  [:command :file_path :path :pattern :query :url :code :name])

(def label-width
  "Characters of an argument kept in a label."
  60)

(def error-width
  "Characters of an error kept in a failed item."
  80)

(def continue-item
  "The trailing item of a list with nothing in progress."
  {:content    "Continue the task"
   :status     :in_progress
   :activeForm "Continuing the task"})

(def empty-state
  "No outcomes yet: the fold's seed."
  {:entries [] :model-driven? false})

;; =============================================================================
;; L1: Calculations
;; =============================================================================

(defn- clip
  "`s` as one line of at most `n` characters."
  [s n]
  (let [one (-> (str s) (str/replace "\n" " ") str/trim)]
    (if (> (count one) n)
      (str (subs one 0 (max 0 (- n 3))) "...")
      one)))

(defn- call-name [call] (msg/mget (msg/mget call :function) :name))

(defn- call-args
  "The arguments of a call as a map: the OpenAI wire form is a JSON string."
  [call]
  (let [a (msg/mget (msg/mget call :function) :arguments)]
    (cond
      (map? a)    a
      (string? a) (try (let [v (json/read-str a)] (if (map? v) v {}))
                       (catch Exception _ {}))
      :else       {})))

(defn call-label
  "A short label for `call`: its tool name and the most telling string
   argument. Pure."
  [call]
  (let [args (call-args call)
        arg  (some (fn [k] (let [v (msg/mget args k)]
                             (when (and (string? v) (not (str/blank? v))) v)))
                   label-keys)]
    (if arg
      (str (call-name call) ": " (clip arg label-width))
      (str (call-name call)))))

(defn- result-text [result] (msg/text-of (msg/content result)))

(defn outcomes
  "One outcome per tool call that has a result, in call order:
   {:tool :label :ok? :error}. A call is paired with its result by
   tool_call_id; a call without a result is skipped. Pure."
  [tool-calls tool-results]
  (let [by-id (into {} (keep (fn [r] (when-let [id (msg/tool-call-id r)] [id r])))
                    tool-results)]
    (into []
          (keep (fn [call]
                  (when-let [result (get by-id (msg/mget call :id))]
                    (let [text (result-text result)
                          bad? (str/starts-with? text rb/failure-prefix)]
                      {:tool  (call-name call)
                       :label (call-label call)
                       :ok?   (not bad?)
                       :error (when bad? (clip text error-width))}))))
          tool-calls)))

(defn outcome-entry
  "The TodoItem plus dedupe :key for one outcome of `outcomes`. Pure."
  [{:keys [label ok? error]}]
  (if ok?
    {:key        label
     :content    (str "Ran " label)
     :status     :completed
     :activeForm (str "Running " label)}
    {:key        label
     :content    (str "Resolve failed " label " - " error)
     :status     :in_progress
     :activeForm (str "Resolving failed " label)}))

(defn- bound
  "`entries` cut to `n`: the oldest completed entry goes first, then the
   oldest entry of any kind."
  [entries n]
  (loop [es (vec entries)]
    (if (<= (count es) n)
      es
      (let [i (or (first (keep-indexed (fn [i e] (when (= :completed (:status e)) i)) es))
                  0)]
        (recur (into (subvec es 0 i) (subvec es (inc i))))))))

(defn- upsert
  "`entries` with `e` last, replacing any earlier entry of the same key."
  [entries e]
  (conj (into [] (remove #(= (:key e) (:key %))) entries) e))

(defn step
  "The state after one turn's `tool-calls` and `tool-results`. A `todo_write`
   call hands the list to the model for good; ignored tools leave no entry;
   every other outcome upserts an entry under its label. Bounded to
   `max-items` (default `default-max-items`). Pure."
  ([state tool-calls tool-results] (step state tool-calls tool-results default-max-items))
  ([state tool-calls tool-results max-items]
   (let [state (or state empty-state)]
     (if (or (:model-driven? state)
             (some #(= model-tool (call-name %)) tool-calls))
       (assoc state :model-driven? true)
       (let [work (remove #(contains? ignored-tools (:tool %))
                          (outcomes tool-calls tool-results))]
         (update state :entries
                 #(bound (reduce upsert % (map outcome-entry work)) max-items)))))))

(defn todos
  "The derived TodoItem list for `state`, or nil when the model drives the
   list or nothing has run yet. The list always carries an :in_progress item:
   the last failure stays one, else `continue-item` is appended. Pure."
  [{:keys [entries model-driven?]}]
  (when (and (not model-driven?) (seq entries))
    (let [items (mapv #(select-keys % [:content :status :activeForm]) entries)]
      (if (some #(= :in_progress (:status %)) items)
        items
        (conj items continue-item)))))

(defn derive-todos
  "The derived list after `turns` ([[tool-calls tool-results] ...], oldest
   first). The fold of `step` from `empty-state`, read through `todos`. Pure."
  [turns]
  (todos (reduce (fn [s [calls results]] (step s calls results)) empty-state turns)))
