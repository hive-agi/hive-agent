(ns hive-agent.todo.recorder
  "The boundary of the auto-derived TODO fallback (EPOCH-T4).

   `hive-agent.todo.derive` is the pure projection; this namespace carries its
   state across a run's turns and writes the derived list to an ITodoStore.
   It decorates a tool executor, `(fn [tool-calls] -> [tool-result-msgs])`, the
   seam both the bb-ling provider and a test can hand in: the decorated
   executor runs the calls, folds their outcomes into the run's state, and
   writes the list, then returns the results untouched.

   The store is a port (basic-tools-mcp.todo-core/ITodoStore), defaulting to
   the process-wide default store, so tests pass an in-memory one. A write
   that fails or throws is logged and swallowed: the fallback must never turn
   a working tool call into a failed one. The list is rewritten only when it
   changed since the last write, which keeps a kanban-backed store from
   churning on every turn of a run that repeats itself.

   The fallback is opt-in (`enabled?`): a spawn's :todo-derive wins, else the
   AGENT_TODO_DERIVE env var, else off. A kanban-backed store writes one task
   per derived item, so it stays off until the fallback is measured."
  (:require [basic-tools-mcp.todo-core :as todo]
            [clojure.string :as str]
            [hive-agent.todo.derive :as derive]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]))

(defn env-flag
  "True/false for \"1\"/\"true\"/\"yes\" and \"0\"/\"false\"/\"no\" (any case), nil
   for anything else. Pure."
  [s]
  (case (some-> s str/lower-case)
    ("1" "true" "yes") true
    ("0" "false" "no") false
    nil))

(defn enabled?
  "Whether a run derives its TODO list from tool outcomes. `spawn-flag` is the
   spawn's own :todo-derive (a boolean wins, including false); `env-value` is
   the AGENT_TODO_DERIVE value. Off when neither says. Pure."
  ([spawn-flag] (enabled? spawn-flag (System/getenv "AGENT_TODO_DERIVE")))
  ([spawn-flag env-value]
   (if (some? spawn-flag)
     (boolean spawn-flag)
     (boolean (env-flag env-value)))))

(defn record-turn!
  "Fold one turn's `tool-calls`/`tool-results` into `state*` (an atom holding
   a derive state) and, when the derived list changed, write it for
   `agent-id` to `store`. Returns the derived list (nil when the model drives
   the list or nothing has run). Never throws."
  [state* store agent-id max-items tool-calls tool-results]
  (try
    (let [before (derive/todos @state*)
          after  (derive/todos (swap! state* derive/step tool-calls tool-results max-items))]
      (when (and (some? after) (not= before after))
        (let [res (todo/write-todos! store agent-id after)]
          (when-not (r/ok? res)
            (log/warn "[todo-derive] derived list not written"
                      {:agent-id agent-id :result res}))))
      after)
    (catch Throwable t
      (log/warn t "[todo-derive] recording failed" {:agent-id agent-id})
      nil)))

(defn wrap-executor
  "`executor` decorated so every batch of calls it runs also feeds the derived
   TODO list of `agent-id`. A nil `executor` stays nil. Options:
     :store      the ITodoStore to write (default: the process default store)
     :max-items  bound of the derived list (default derive/default-max-items)"
  ([executor agent-id] (wrap-executor executor agent-id nil))
  ([executor agent-id {:keys [store max-items]}]
   (when executor
     (let [state* (atom derive/empty-state)]
       (fn derived-executor [tool-calls]
         (let [results (executor tool-calls)]
           (record-turn! state* (or store (todo/default-store)) agent-id
                         (or max-items derive/default-max-items)
                         tool-calls results)
           results))))))

(defn maybe-wrap-executor
  "`executor` wrapped by `wrap-executor` when the spawn `cfg` turns the
   fallback on (`enabled?` of its :todo-derive), else `executor` unchanged.
   The agent id is the cfg's :agent-id. The single seam the loop calls."
  [executor cfg]
  (if (and executor (enabled? (:todo-derive cfg)))
    (wrap-executor executor (:agent-id cfg))
    executor))
