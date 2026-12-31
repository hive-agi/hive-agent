;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.transcript.mcp-tools
  "MCP-tool surface for the SplitTranscriptStore.

   Exposes a single top-level `transcript` MCP tool with sub-commands:

     get     — Fetch a single entry by `:vec-storage-id`. Looks up the agent
               by structural Datalevin scan (vec-storage-id is unique across
               agents, but a `:agent_id` filter is supported for hot paths).
     list    — Return all entries for an agent ordered by turn. Supports
               `:since_turn` cursor and `:limit`.
     search  — Vector-rank entries via `ITranscriptIndex/semantic-search`.
               Payload filters: `:agent_id` `:project_id` `:role`
               `:start_ms` `:end_ms` `:limit`.
     stats   — Per-agent embedding-status counts (pending/ready/failed/total)
               + sweeper status snapshot.

   All commands route through the registered transcript store
   (`hive-mcp.events.handlers.transcript/get-store`). When the agent has
   no registered store the tool returns an `:transcript/no-store` error
   so callers can ensure-store first via the lifecycle path.

   Why a separate ns from the core transcript stack: keeps MCP plumbing
   (json wrapping, schema, error formatting) out of the storage modules.
   Mirrors `hive-agent.auth.mcp-tool` shape for installer consistency."
  (:require [clojure.string :as str]
            [hive-agent.loop.transcript.split-store :as split]
            [hive-agent.loop.transcript.store :as tstore]
            [hive-agent.loop.transcript.sweeper :as sweeper]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.transcript.claude-code-ingest :as cc-ingest]
            [hive-agent.tools.caller :as caller]))

;; =============================================================================
;; MCP response shaping
;; =============================================================================

(defn- mcp-edn
  "Render any value as a single-line edn text response."
  [v]
  {:type "text" :text (pr-str v)})

(defn- mcp-error
  [category details]
  {:type "text"
   :text (pr-str {:error category :details details})
   :isError true})

;; =============================================================================
;; Store resolution
;; =============================================================================

(defn- resolve-store
  "Look up the registered transcript store for `agent-id` via hive-agent's
   registry. When the agent's session has ended (store deregistered), lazily
   reopen the persisted store from config so completed lings stay queryable.
   Returns nil when no store can be resolved."
  [agent-id]
  (try
    (when-let [getter (requiring-resolve 'hive-agent.loop.transcript.handlers/get-store)]
      (or (getter agent-id)
          (when-let [ensure! (requiring-resolve
                              'hive-agent.loop.transcript.handlers/handle-transcript-ensure-store!)]
            (ensure! {:agent-id agent-id})
            (getter agent-id))))
    (catch Throwable _ nil)))

(defn- resolve-store-snapshot
  "Snapshot of [[agent-id store] ...] across the registry."
  []
  (try
    (when-let [snapshot (requiring-resolve 'hive-agent.loop.transcript.handlers/store-registry-snapshot)]
      (vec (snapshot)))
    (catch Throwable _ [])))

(defn- split-store?
  [store]
  (and (record? store)
       (contains? store :structural)
       (contains? store :index)))

;; =============================================================================
;; Pure projections
;; =============================================================================

(defn- entry->payload
  "Strip per-entry payload to MCP-safe shape: trim long content, drop
   internal :db/id, surface tool-call summary."
  [entry]
  (cond-> {:agent-id     (:transcript/agent-id     entry)
           :project-id   (:transcript/project-id   entry)
           :turn         (:transcript/turn         entry)
           :role         (some-> (:transcript/role entry) name)
           :timestamp    (:transcript/timestamp    entry)
           :cost-usd     (:transcript/cost-usd     entry)
           :vec-storage-id (:transcript/vec-storage-id entry)
           :embedding-status (some-> (:transcript/embedding-status entry) name)
           :embedding-attempts (:transcript/embedding-attempts entry)
           :content      (let [s (str (or (:transcript/content entry) ""))]
                           (if (<= (count s) 2000) s (str (subs s 0 2000) "…")))
           :tool-calls   (mapv (fn [tc]
                                 (cond-> {:name      (:tool-call/name tc)
                                          :arguments (:tool-call/arguments tc)}
                                   (:tool-call/id tc) (assoc :id (:tool-call/id tc))))
                               (or (:transcript/tool-calls entry) []))}
    (some? (:score entry))                   (assoc :score (:score entry))
    (:transcript/thinking entry)             (assoc :thinking (:transcript/thinking entry))
    (:transcript/tool-call-id entry)         (assoc :tool-call-id (:transcript/tool-call-id entry))
    (:transcript/tool-name entry)            (assoc :tool-name (:transcript/tool-name entry))
    (some? (:transcript/tool-ok? entry))     (assoc :tool-ok? (:transcript/tool-ok? entry))
    (:transcript/tool-duration-ms entry)     (assoc :tool-duration-ms (:transcript/tool-duration-ms entry))
    (:transcript/kanban-task-id entry)       (assoc :kanban-task-id (:transcript/kanban-task-id entry))))

(defn- status-counts
  "Frequency-count `:transcript/embedding-status` over a vec of entries."
  [entries]
  (let [counts (frequencies (map (fn [e]
                                   (some-> (:transcript/embedding-status e) name))
                                 entries))]
    {:total   (count entries)
     :pending (get counts "pending" 0)
     :ready   (get counts "ready"   0)
     :failed  (get counts "failed"  0)
     :other   (->> counts
                   (remove (fn [[k _]] (#{"pending" "ready" "failed" nil} k)))
                   (into {}))}))

;; =============================================================================
;; Command handlers
;; =============================================================================

(defn handle-get
  "Fetch a single entry by `:vec_storage_id`. Requires `:agent_id` to scope
   the lookup (vec-storage-id is globally unique, but registry is keyed by
   agent — this avoids a full registry scan)."
  [{:keys [agent_id vec_storage_id]}]
  (cond
    (str/blank? agent_id)
    (mcp-error :transcript/missing-agent-id {:hint "Pass :agent_id."})

    (str/blank? vec_storage_id)
    (mcp-error :transcript/missing-vec-storage-id {:hint "Pass :vec_storage_id."})

    :else
    (if-let [store (resolve-store agent_id)]
      (let [agent-r (tstore/query-by-agent store agent_id)]
        (if (r/ok? agent-r)
          (let [hit (->> (:ok agent-r)
                         (filter #(= vec_storage_id (str (:transcript/vec-storage-id %))))
                         first)]
            (if hit
              (mcp-edn {:status :ok :entry (entry->payload hit)})
              (mcp-error :transcript/not-found
                         {:agent-id       agent_id
                          :vec-storage-id vec_storage_id})))
          (mcp-error :transcript/query-failed
                     {:agent-id agent_id :details (dissoc agent-r :error)})))
      (mcp-error :transcript/no-store
                 {:agent-id agent_id
                  :hint     "Trigger :transcript/session-started first to register a store."}))))

(defn handle-list
  "Return entries for an agent. Optional cursor :since_turn + :limit."
  [{:keys [agent_id since_turn limit]
    :or   {limit 50}}]
  (if (str/blank? agent_id)
    (mcp-error :transcript/missing-agent-id {:hint "Pass :agent_id."})
    (if-let [store (resolve-store agent_id)]
      (let [r (if since_turn
                (tstore/transcript-since store {:turn (long since_turn)})
                (tstore/query-by-agent store agent_id))]
        (if (r/ok? r)
          (let [all (vec (:ok r))
                lim (max 1 (min 1000 (long limit)))
                out (take lim all)]
            (mcp-edn {:status   :ok
                      :agent-id agent_id
                      :count    (count out)
                      :total    (count all)
                      :entries  (mapv entry->payload out)}))
          (mcp-error :transcript/query-failed
                     {:agent-id agent_id :details (dissoc r :error)})))
      (mcp-error :transcript/no-store
                 {:agent-id agent_id}))))

(defn handle-search
  "Vector-rank transcript entries via the index half of the SplitTranscriptStore.
   Requires :query. Optional payload filters: :agent_id :project_id :role
   :start_ms :end_ms :limit."
  [{:keys [query agent_id project_id role start_ms end_ms limit]
    :or   {limit 20}}]
  (cond
    (str/blank? query)
    (mcp-error :transcript/missing-query {:hint "Pass :query."})

    (str/blank? agent_id)
    (mcp-error :transcript/missing-agent-id
               {:hint "Pass :agent_id — search routes through that agent's split store."})

    :else
    (if-let [store (resolve-store agent_id)]
      (if-not (satisfies? tstore/ITranscriptIndex store)
        (mcp-error :transcript/index-unavailable
                   {:agent-id agent_id
                    :hint     "Active store is not a SplitTranscriptStore — search requires the qdrant index half."})
        (let [opts (cond-> {:query query :limit (max 1 (min 200 (long limit)))}
                     agent_id   (assoc :agent-id   agent_id)
                     project_id (assoc :project-id project_id)
                     role       (assoc :role       (keyword role))
                     (and start_ms end_ms) (assoc :time-range [(long start_ms) (long end_ms)]))
              r    (tstore/semantic-search store opts)]
          (if (r/ok? r)
            (mcp-edn {:status :ok
                      :count  (count (:ok r))
                      :hits   (mapv entry->payload (:ok r))})
            (mcp-error :transcript/search-failed
                       {:agent-id agent_id :details (dissoc r :error)}))))
      (mcp-error :transcript/no-store
                 {:agent-id agent_id}))))

(defn- per-agent-stats
  [agent-id store]
  (let [r (tstore/query-by-agent store agent-id)]
    (if (r/ok? r)
      (assoc (status-counts (:ok r))
             :agent-id agent-id
             :split?   (split-store? store))
      {:agent-id agent-id :error (or (:error r) :unknown)})))

(defn handle-stats
  "Per-agent embedding-status counts. Without :agent_id, returns stats
   for every registered store + the sweeper handle."
  [{:keys [agent_id]}]
  (let [sweeper-status (sweeper/status)]
    (if (str/blank? agent_id)
      (let [agents (resolve-store-snapshot)]
        (mcp-edn {:status   :ok
                  :sweeper  sweeper-status
                  :agents   (mapv (fn [[aid st]] (per-agent-stats aid st)) agents)}))
      (if-let [store (resolve-store agent_id)]
        (mcp-edn {:status  :ok
                  :sweeper sweeper-status
                  :agent   (per-agent-stats agent_id store)})
        (mcp-error :transcript/no-store
                   {:agent-id agent_id})))))

;; =============================================================================
;; Chat points: the runs a ling can be resumed or branched from
;; =============================================================================

(defn- chat-point-store []
  ((requiring-resolve 'hive-agent.config/resolve-chat-point-store)))

(defn- clip [s n]
  (let [s (str s)] (subs s 0 (min n (count s)))))

(defn handle-runs
  "Recorded runs, newest first, with their parent point and tip: the points
   a spawn's :resume can name."
  [{:keys [limit]}]
  (let [store (chat-point-store)
        runs  (->> (cp/list-runs store)
                   (sort-by #(get-in % [:run/meta :created] 0) >)
                   (take (max 1 (min 500 (long (or limit 100))))))]
    (mcp-edn {:status :ok
              :count  (count runs)
              :runs   (mapv (fn [r] {:run-id (:run/id r)
                                     :parent (:run/parent r)
                                     :task   (clip (:run/task r) 160)
                                     :meta   (:run/meta r)
                                     :tip    (cp/tip store (:run/id r))})
                            runs)})))

(def ^:private default-run-content-chars 400)

(defn- content-limit
  "Chars of each message kept by `run`: nil keeps it whole (`full` true), a
   positive `max_chars` caps it, anything else is the 400-char preview."
  [{:keys [full max_chars]}]
  (let [n (when (some? max_chars)
            (try (long (if (string? max_chars) (parse-long max_chars) max_chars))
                 (catch Throwable _ nil)))]
    (cond
      (or (true? full) (= "true" full)) nil
      (and n (pos? n))                  n
      :else                             default-run-content-chars)))

(defn- message-row [limit {s :seq t :turn m :message}]
  (cond-> {:seq s :turn t :role (:role m)
           :content (if limit (clip (:content m) limit) (str (:content m)))}
    (seq (:tool_calls m))
    (assoc :tool-calls (mapv #(get-in % [:function :name]) (:tool_calls m)))))

(defn handle-run
  "One run's conversation, ancestors included, as {:seq :turn :role :content}
   rows. Content is clipped to 400 chars by default; `full` returns it whole
   and `max_chars` sets another cap (the store keeps it whole either way)."
  [{:keys [run_id at_seq at_turn limit] :as params}]
  (if (str/blank? run_id)
    (mcp-error :chat-point/missing-run-id {:hint "pass :run_id (see the runs command)"})
    (let [store (chat-point-store)
          at    (cond at_seq {:seq (long at_seq)} at_turn {:turn (long at_turn)})
          rows  (cp/lineage store run_id at)]
      (mcp-edn {:status   :ok
                :run-id   run_id
                :run      (cp/get-run store run_id)
                :tip      (cp/tip store run_id)
                :count    (count rows)
                :messages (mapv (partial message-row (content-limit params))
                                (take-last (max 1 (min 500 (long (or limit 50)))) rows))}))))

;; =============================================================================
;; Coordinator ingest: Claude Code sessions into the transcript store
;; =============================================================================

(defn request-caller
  "Who is calling, as the ingest's caller check reads it:
   {:ling? (a ling's delegated call, hive-agent.tools.caller, bound by the
           tool bridge) :caller-id (hive-mcp's request context: the verified
           caller id when the spawn credential verified, else the transport's
           `_caller_id`, which bb-mcp stamps as `coordinator:<8 hex>` for a
           Claude Code session)}. Soft-resolved: off-host the caller id is nil
   and the ingest refuses."
  []
  {:ling?     (caller/ling-call?)
   :caller-id (try (when-let [f (requiring-resolve 'hive-mcp.context.request/current-caller-id)]
                     (f))
                   (catch Throwable _ nil))})

(defn handle-ingest
  "Ingest one Claude Code coordinator session (:session_id, :transcript_path)
   past its saved cursor. This JVM is the only writer of the store; a hook
   sends the two ids here and never opens the store itself. Refused (and
   nothing stored) unless the session's project is opted in by config and
   not sealed."
  [{:keys [session_id transcript_path]}]
  (cond
    (str/blank? session_id)
    (mcp-error :ingest/missing-session-id {:hint "Pass :session_id."})

    (str/blank? transcript_path)
    (mcp-error :ingest/missing-transcript-path {:hint "Pass :transcript_path (the session's .jsonl)."})

    :else
    (let [res (cc-ingest/ingest! session_id transcript_path {:caller (request-caller)})]
      (if (r/ok? res)
        (mcp-edn (assoc (:ok res) :status :ok))
        (mcp-error (:error res) (dissoc res :error))))))

;; =============================================================================
;; Dispatch
;; =============================================================================

(def ^:private command-handlers
  {"get"    #'handle-get
   "list"   #'handle-list
   "search" #'handle-search
   "stats"  #'handle-stats
   "runs"   #'handle-runs
   "run"    #'handle-run
   "ingest" #'handle-ingest})

(defn handle-transcript
  "Top-level dispatcher. Routes on :command and never lets exceptions
   leak past the MCP boundary."
  [{:keys [command] :as params}]
  (try
    (if-let [h (get command-handlers command)]
      (h params)
      (mcp-error :transcript/unknown-command
                 {:command   command
                  :available (vec (sort (keys command-handlers)))}))
    (catch Throwable t
      (log/warn "[transcript-tool] dispatch threw" {:err (.getMessage t)})
      (mcp-error :transcript/exception
                 {:message (.getMessage t)
                  :class   (-> t class .getName)}))))

;; =============================================================================
;; Tool definition
;; =============================================================================

(def tool-def
  {:name "transcript"
   :description (str "Query the SplitTranscriptStore (per-agent Datalevin structural "
                     "+ qdrant semantic index). Commands:\n"
                     "  get     — Fetch one entry by vec_storage_id (requires :agent_id).\n"
                     "  list    — All entries for an agent (cursor :since_turn, :limit).\n"
                     "  search  — Vector-rank entries via qdrant; payload filters on "
                     ":agent_id :project_id :role :start_ms :end_ms.\n"
                     "  stats   — Embedding-status counts per agent + sweeper handle. "
                     "Without :agent_id, returns stats for every registered store.\n"
                     "  runs    — Chat-point runs (lossless, resumable conversations): "
                     "id, parent point, task, tip.\n"
                     "  run     — One run's conversation with ancestors, as seq/turn rows "
                     "(:run_id, optional :at_seq/:at_turn, :limit). To continue it, spawn "
                     "a ling with :resume {:run-id <id>}; to branch, add :at {:seq n} and "
                     ":prompt \"<new instruction>\".\n"
                     "  ingest  — Ingest a Claude Code coordinator session into the store as "
                     "agent coordinator:<8 hex> (:session_id, :transcript_path); only for "
                     "projects opted in by config and not sealed; resumes past its cursor.")
   :inputSchema {:type "object"
                 :properties
                 {"command"    {:type "string"
                                :enum (vec (sort (keys command-handlers)))
                                :description "Operation to perform."}
                  "agent_id"   {:type "string"
                                :description "Agent session id (required for get/list/search)."}
                  "vec_storage_id" {:type "string"
                                    :description "[get] Entry's vector-index uuid (backend-neutral)."}
                  "since_turn" {:type "integer"
                                :description "[list] Return entries with turn > this cursor."}
                  "limit"      {:type "integer"
                                :description "Max rows to return. list default 50, search default 20."}
                  "query"      {:type "string"
                                :description "[search] Natural-language query for vector recall."}
                  "project_id" {:type "string"
                                :description "[search] Optional payload filter."}
                  "role"       {:type "string"
                                :enum ["user" "assistant" "tool" "system"]
                                :description "[search] Optional payload filter on role."}
                  "start_ms"   {:type "integer"
                                :description "[search] Optional time-range start (epoch ms)."}
                  "end_ms"     {:type "integer"
                                :description "[search] Optional time-range end (epoch ms)."}
                  "run_id"     {:type "string"
                                :description "[run] Chat-point run id (from runs, or a spawn result's :chat-point)."}
                  "at_seq"     {:type "integer"
                                :description "[run] Show the conversation up to this seq."}
                  "at_turn"    {:type "integer"
                                :description "[run] Show the conversation up to this turn."}
                  "full"       {:type "boolean"
                                :description "[run] Return each message's whole content instead of the 400-char preview."}
                  "max_chars"  {:type "integer"
                                :description "[run] Cap each message's content at N chars (default 400; full wins)."}
                  "session_id" {:type "string"
                                :description "[ingest] Claude Code session id (the hook payload's session_id)."}
                  "transcript_path" {:type "string"
                                     :description "[ingest] Path of the session's .jsonl (the hook payload's transcript_path)."}}
                 :required ["command"]}
   :handler handle-transcript})

;; =============================================================================
;; Installation
;; =============================================================================

(defn install!
  "Register the `transcript` MCP tool with hive-mcp's extensions registry.
   Idempotent. Falls back to a warn log when hive-mcp is absent."
  []
  (try
    (let [register! (requiring-resolve 'hive-mcp.extensions.registry/register-tool!)]
      (if register!
        (do (register! tool-def)
            (log/info "[hive-agent] Registered MCP tool: transcript"))
        (log/warn "[hive-agent] hive-mcp.extensions.registry/register-tool! not resolvable — transcript tool NOT registered")))
    (catch Throwable t
      (log/warn "[hive-agent] transcript tool registration failed" {:err (.getMessage t)}))))
