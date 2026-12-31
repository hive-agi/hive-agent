(ns hive-agent.todo.kanban-store
  "ITodoStore backed by hive-mcp kanban.

   Persists session todos as kanban tasks tagged
   `session-todo` + `session-agent:<agent-id>` so they survive process
   restarts and merge with the rest of the kanban surface.

   Status mapping ITodoStore ↔ kanban:
     :pending     ↔ \"todo\"
     :in_progress ↔ \"inprogress\"
     :completed   ↔ \"done\"

   Replace-the-list semantics: on each `-write-todos!`, the existing
   tagged tasks for the agent are deleted, then the new list is created.
   Race-prone under concurrent writers from the same agent — fine for
   single-loop session use, not for multi-writer fan-in.

   DIP: this ns names NO concrete hive-mcp handler at compile time. Every
   memory-kanban handler is late-bound via `requiring-resolve` (see the
   `kanban-*` delays), so hive-agent compiles and loads even when hive-mcp
   is absent from the classpath — a missing handler degrades to a warn.

   Wire at boot or via REPL:
     (require 'hive-agent.todo.kanban-store)
     (hive-agent.todo.kanban-store/install!)"
  (:require [basic-tools-mcp.todo-core :as todo]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-dsl.result :as r]))

(def ^:private session-todo-tag "session-todo")

(defn- agent-tag [agent-id]
  (str "session-agent:" (name agent-id)))

(def ^:private status->kanban
  {:pending     "todo"
   :in_progress "inprogress"
   :completed   "done"})

(def ^:private kanban->status
  (zipmap (vals status->kanban) (keys status->kanban)))

;; =============================================================================
;; Late-bound hive-mcp.tools.memory-kanban handlers (DIP boundary)
;; =============================================================================
;; hive-agent must COMPILE without hive-mcp on the classpath (addon→core is a
;; call-time dependency, not a compile-time one). Each handler is resolved
;; lazily through a cached `delay`; a missing handler degrades to a warn + nil
;; rather than a compile error or a hard NPE.

(defn- resolve-kanban
  "Resolve a hive-mcp.tools.memory-kanban handler var, or nil when hive-mcp
   (or that specific handler) is absent from the classpath."
  [handler-name]
  (try (requiring-resolve (symbol "hive-mcp.tools.memory-kanban" handler-name))
       (catch Throwable _ nil)))

(def ^:private kanban-list-slim (delay (resolve-kanban "handle-mem-kanban-list-slim")))
(def ^:private kanban-create    (delay (resolve-kanban "handle-mem-kanban-create")))
(def ^:private kanban-move      (delay (resolve-kanban "handle-mem-kanban-move")))
;; hive-mcp v0.16.5+ exposes handle-mem-kanban-delete; older versions don't.
(def ^:private kanban-delete    (delay (resolve-kanban "handle-mem-kanban-delete")))

(def ^:private kanban-get       (delay (resolve-kanban "handle-mem-kanban-get")))

(def default-handlers
  "The late-bound memory-kanban handlers, keyed by role. A handler is a
   delay holding a var (or nil when hive-mcp is absent) or a plain fn."
  {:list-slim kanban-list-slim
   :create    kanban-create
   :move      kanban-move
   :delete    kanban-delete
   :get       kanban-get})

(defn- handler-fn [h] (if (delay? h) @h h))

(defn- kanban-call
  "Invoke a memory-kanban handler with `params`; warn + return nil when the
   handler is unavailable (hive-mcp absent or version too old)."
  [handler op params]
  (if-let [f (handler-fn handler)]
    (f params)
    (do (println "[hive-agent WARN] kanban-store:" op
                 "unavailable — hive-mcp.tools.memory-kanban not on classpath")
        nil)))

;; =============================================================================
;; Adapters: kanban entry  ↔  TodoItem
;; =============================================================================

(defn- todo->task-params
  [agent-id {:keys [content status activeForm]}]
  {:title       content
   :description (json/write-str {:activeForm activeForm
                                 :session-todo true})
   :priority    "medium"
   :context     {:active-form activeForm
                 :todo-status (status->kanban status)
                 :session-agent (name agent-id)}})

(defn- entry->todo
  "Best-effort recover an ITodoStore TodoItem from a kanban entry's content."
  [{:keys [title content status]}]
  (let [parsed (try
                 (when (string? content)
                   (json/read-str content :key-fn keyword))
                 (catch Throwable _ nil))]
    {:content    (or title (:title parsed) "")
     :status     (or (kanban->status status) :pending)
     :activeForm (or (:activeForm parsed) title "")}))

;; =============================================================================
;; Kanban Operations (thin wrappers — keep handlers behind one boundary)
;; =============================================================================

(defn parse-list-response
  "Task rows out of a memory-kanban list response. The handlers answer with
   an mcp-json envelope {:type \"text\" :text <json>}: the rows live in the
   JSON text, not under :tasks / :entries. Reading the map keys alone always
   saw [] there, so a write never deleted the previous batch and every
   todo_write piled a fresh copy onto the board. Legacy {:tasks ..} /
   {:entries ..} maps still read. Errors, blanks and unparseable text read
   as no rows."
  [resp]
  (cond
    (nil? resp) []
    (:isError resp) []
    (sequential? (:tasks resp)) (vec (:tasks resp))
    (sequential? (:entries resp)) (vec (:entries resp))
    (string? (:text resp))
    (let [parsed (try (json/read-str (:text resp) :key-fn keyword)
                      (catch Throwable _ nil))]
      (cond
        (sequential? parsed) (vec parsed)
        (sequential? (:tasks parsed)) (vec (:tasks parsed))
        (sequential? (:entries parsed)) (vec (:entries parsed))
        :else []))
    :else []))

(defn- parse-entry-response
  "One entry map out of a memory-kanban get response, or nil."
  [resp]
  (when (and (string? (:text resp)) (not (:isError resp)))
    (let [parsed (try (json/read-str (:text resp) :key-fn keyword)
                      (catch Throwable _ nil))]
      (when (and (map? parsed) (not (:error parsed)))
        parsed))))

(defn- list-agent-tasks
  [handlers agent-id]
  (parse-list-response
   (kanban-call (:list-slim handlers) :list-slim
                {:tags [session-todo-tag (agent-tag agent-id)]
                 :tag_match "all"
                 :include_descendants false})))

(defn- create-task!
  [handlers agent-id item]
  (let [params (assoc (todo->task-params agent-id item)
                      :tags [session-todo-tag (agent-tag agent-id)])]
    (kanban-call (:create handlers) :create params)))

(defn- delete-task!
  "Hard-delete when handler available, else soft-move to :done."
  [handlers task-id]
  (if-let [del (handler-fn (:delete handlers))]
    (del {:task_id task-id})
    (kanban-call (:move handlers) :move {:task_id task-id :new_status "done"})))

(defn- delete-tasks!
  [handlers tasks]
  (doseq [{:keys [id task-id]} tasks]
    (when-let [tid (or id task-id)]
      (delete-task! handlers tid))))

(defn- entry-tags
  "Tags of a listed row; slim rows carry none, so fetch the entry."
  [handlers {:keys [id tags]}]
  (or (seq tags)
      (when id
        (:tags (parse-entry-response
                (kanban-call (:get handlers) :get {:task_id id}))))))

;; =============================================================================
;; ITodoStore Implementation
;; =============================================================================

(defrecord KanbanTodoStore [handlers]
  todo/ITodoStore
  (-store-id [_] :kanban)

  (-read-todos [_ agent-id]
    (r/ok (mapv entry->todo (list-agent-tasks handlers agent-id))))

  (-write-todos! [_ agent-id validated]
    (let [existing       (list-agent-tasks handlers agent-id)
          old            (mapv entry->todo existing)
          all-completed? (and (seq validated)
                              (every? #(= :completed (:status %)) validated))
          stored         (if all-completed? [] validated)]
      ;; Replace-list: drop existing, then create new (unless all completed)
      (delete-tasks! handlers existing)
      (doseq [item stored]
        (create-task! handlers agent-id item))
      (r/ok {:old            old
             :new            validated
             :stored         stored
             :all-completed? all-completed?})))

  (-clear-todos! [_ agent-id]
    (let [existing (list-agent-tasks handlers agent-id)
          old      (mapv entry->todo existing)]
      (delete-tasks! handlers existing)
      (r/ok {:cleared old})))

  (-list-agents [_]
    (let [tasks      (parse-list-response
                      (kanban-call (:list-slim handlers) :list-slim
                                   {:tags [session-todo-tag]
                                    :tag_match "all"
                                    :include_descendants true}))
          tag-prefix "session-agent:"
          agents     (->> tasks
                          (mapcat #(entry-tags handlers %))
                          (filter #(str/starts-with? (str %) tag-prefix))
                          (map #(subs (str %) (count tag-prefix)))
                          distinct
                          sort)]
      (r/ok (vec agents)))))

(defn make-kanban-store
  "A KanbanTodoStore over `handlers` (default: the late-bound hive-mcp
   memory-kanban handlers). Tests pass stub handlers that answer with the
   same mcp-json envelopes."
  ([] (make-kanban-store default-handlers))
  ([handlers] (->KanbanTodoStore (merge default-handlers handlers))))

(defn install!
  "Install the KanbanTodoStore as the process-wide default todo store.
   Returns the PRIOR default store so the caller (HiveAgentAddon.initialize!)
   can restore it on teardown."
  []
  (let [prior (todo/default-store)]
    (todo/set-default-store! (make-kanban-store))
    prior))

(defn uninstall!
  "Restore a previously-captured default todo store (from install!).
   No-op when prior is nil."
  [prior]
  (when prior
    (todo/set-default-store! prior)))
