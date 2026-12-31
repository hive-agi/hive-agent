;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.tools.agent.broadcast
  "Scoped agent broadcast. Recipient selection is pure; delivery uses a host port."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.swarm.response :refer [mcp-error mcp-json]]
            [hive-agent.swarm.kill-tree :as tree]))

(defn- live-row?
  "A registry row that can receive a broadcast: it has an id, is not in a
   terminal status and is not marked dead."
  [row]
  (and (:slave/id row)
       (not (contains? #{:completed :failed :killed :stopped :dead :stale}
                       (:slave/status row)))
       (not= false (:slave/alive? row))))

(defn lineage-parent
  "The parent whose direct lings SCOPE addresses for CALLER, given registry
   ROWS: the caller itself for children, its session (a coordinator caller,
   else the parent of the caller's row) for session, nil for any other
   scope. Pure."
  [rows caller scope]
  (case scope
    "children" (when-not (str/blank? caller) caller)
    "session"  (if (str/starts-with? (or caller "") "coordinator:")
                 caller
                 (some #(when (= caller (:slave/id %)) (tree/row-parent %)) rows))
    nil))

(defn recipients
  "Live recipient ids in ROWS for CALLER and SCOPE. Unknown parents are never
   implicitly promoted to a global audience. PROJECT-ID must be supplied for
   project scope. Session includes every direct ling of the caller's session.

   BEAT-IDS are the lings the process pulse (`ss pulse parent=<p>`) shows
   alive under the scope's `lineage-parent`; they join children and session
   scope, so a live ling the registry lost (no row, or a row the stale
   filter hid) is still reached. They are only ever lings of that one
   parent, so they never widen the audience past it."
  ([rows caller scope project-id] (recipients rows caller scope project-id nil))
  ([rows caller scope project-id beat-ids]
   (let [parent    (lineage-parent rows caller scope)
         from-rows (->> rows
                        (filter (fn [row]
                                  (and (live-row? row)
                                       (case scope
                                         ("children" "session") (and parent (= parent (tree/row-parent row)))
                                         "project" (= project-id (:slave/project-id row))
                                         "all" true
                                         false))))
                        (map :slave/id))
         from-beats (when (and parent (contains? #{"children" "session"} scope))
                      (remove #(or (str/blank? %) (= % caller) (= % parent)) beat-ids))]
     (->> (concat from-rows from-beats)
          distinct
          sort
          vec))))

(defn empty-scope-message
  "Why SCOPE reached nobody for CALLER: the caller, and the parents the live
   lings in ROWS do name with how many each, so a parent-id mismatch (a
   spawn recorded under another spelling of the caller) is visible. Pure."
  [rows caller scope]
  (let [parents (->> rows (filter live-row?) (map #(or (tree/row-parent %) "(none)")) frequencies)]
    (str "No lings in broadcast scope " scope " for caller " (pr-str caller)
         (if (seq parents)
           (str "; live lings name these parents: "
                (str/join ", " (map (fn [[p n]] (str p " (" n ")")) (sort-by key parents))))
           "; no live lings are registered"))))

(defn exception-reason
  "A non-blank reason for exception E: its message, else its class, followed
   by each cause in the chain that adds one. Never nil, so a failure can never
   read as a delivery. Pure."
  [^Throwable e]
  (let [one (fn [^Throwable t]
              (let [msg (ex-message t)]
                (if (str/blank? msg) (.getName (class t)) msg)))]
    (->> (iterate ex-cause e)
         (take-while some?)
         (take 4)
         (map one)
         distinct
         (str/join "; caused by: "))))

(defn dispatch-outcome
  "Outcome of delivering to ID through DISPATCH. Success is {:id :task-id};
   failure is {:id :reason :error} where :reason is :dispatch-refused (the host
   answered an MCP error), :dispatch-threw or :bad-dispatch-result, and :error
   is always a non-blank string naming the cause."
  [dispatch id prompt]
  (try
    (let [result (dispatch id prompt)]
      (cond
        (:isError result)
        {:id id :reason :dispatch-refused
         :error (if (str/blank? (:text result))
                  "dispatch returned an error with no message"
                  (:text result))}

        (str/blank? (:text result))
        {:id id :reason :bad-dispatch-result :error "dispatch returned no result text"}

        :else
        ;; a nudge answers plain text, not a task envelope: delivered, no task id
        {:id id :task-id (let [v (try (json/read-str (:text result) :key-fn keyword)
                                      (catch Exception _ nil))]
                           (when (map? v) (:task-id v)))}))
    (catch Exception e
      {:id id :reason :dispatch-threw :error (exception-reason e)})))

(defn- failed? [outcome] (contains? outcome :reason))

(defn none-delivered-message
  "Why a broadcast reached none of its recipients: each target and its cause. Pure."
  [scope failures]
  (str "Broadcast in scope " scope " reached none of its " (count failures) " recipient(s): "
       (str/join "; " (map (fn [{:keys [id reason error]}]
                             (str id " (" (name reason) "): " error))
                           failures))))

(defn- param-refusal
  "The mcp-error refusing PARAMS for its missing or invalid parameter, or nil
   when the broadcast may proceed. Pure."
  [{:keys [prompt scope project_id _caller_id]}]
  (let [scope (or scope "children")]
    (cond
      (str/blank? prompt) (mcp-error "prompt is required")
      (not (contains? #{"children" "session" "project" "all"} scope))
      (mcp-error "scope must be children, session, project, or all")
      (and (contains? #{"children" "session"} scope) (str/blank? _caller_id))
      (mcp-error "Caller identity is required for children/session broadcast")
      (and (= scope "project") (str/blank? project_id))
      (mcp-error "project_id is required for project broadcast"))))

(defn- pulse-beats
  "The lings the process pulse shows alive under PARENT, or nil when the host
   has no :beats port or it throws. Effectful."
  [host parent]
  (when-let [beats (and parent (:beats host))]
    (try (vec (beats parent))
         (catch Exception _ nil))))

(defn live-loop-outcome
  "Deliver PROMPT to ID through the loop that runs under ID in this process
   (hive-agent.loop.run-guard), queueing it at the loop's next turn boundary.
   The route for a ling spawned with resume={run_id}: it runs under a new id
   the host registry may hold no row for, so the host's dispatch answers
   \"Agent not found\". nil when no live
   loop holds ID or it refused the message."
  [id prompt]
  (when-let [lp (try ((requiring-resolve 'hive-agent.loop.run-guard/live) id)
                     (catch Throwable _no-run-guard nil))]
    (let [r (try ((requiring-resolve 'hive-contracts.agent.ports/send-message!) lp prompt)
                 (catch Throwable _loop-refused nil))]
      (when (:sent? r)
        {:id id :task-id nil :via :live-loop}))))

(defn deliver-outcome
  "OUTCOME of the host route to ID, or, when it failed and a live loop runs
   under ID here, the live loop's delivery instead. Never hides a failure no
   live loop can repair."
  [outcome id prompt]
  (if (failed? outcome)
    (or (live-loop-outcome id prompt) outcome)
    outcome))

(defn- recipient-sender
  "A fn delivering PROMPT to one recipient id: through :nudge when the id has
   no registry row and the host has a nudge port, else :dispatch; a failure
   falls back to the live loop under the id (deliver-outcome). Effectful."
  [host row-ids prompt]
  (fn [id]
    (deliver-outcome
     (if (and (:nudge host) (not (contains? row-ids id)))
       (dispatch-outcome (:nudge host) id prompt)
       (dispatch-outcome (:dispatch host) id prompt))
     id prompt)))

(defn- deliver-broadcast
  "Send PROMPT to IDS in SCOPE through HOST (with the registry ROWS), answering
   the MCP response. Partial deliveries report both ids and failures; reaching
   none is an error naming each target and its cause. Effectful."
  [{:keys [host rows ids scope prompt]}]
  (let [row-ids   (set (keep :slave/id rows))
        send      (recipient-sender host row-ids prompt)
        outcomes  (mapv send ids)
        delivered (filterv (complement failed?) outcomes)
        failures  (filterv failed? outcomes)]
    (if (empty? delivered)
      (mcp-error (none-delivered-message scope failures))
      (mcp-json {:scope scope
                 :recipient-ids (mapv :id delivered)
                 :delivered-count (count delivered)
                 :task-ids (mapv :task-id delivered)
                 :failed (mapv #(update % :reason name) failures)}))))

(defn handle-broadcast*
  "Broadcast through HOST {:all-slaves (fn []) :dispatch (fn [id prompt])
   :beats (fn [parent]) :nudge (fn [id prompt])}. A dispatch or nudge result
   is an MCP envelope. :beats (optional) names the lings the process pulse
   shows alive under a parent, the set `ss pulse parent=<p>` lists; for
   children and session scope they join the registry's lings, and a ling
   only the pulse knows (no registry row to dispatch to) is reached through
   :nudge when the host has one. Partial deliveries report both ids and
   failures (each naming the target and its cause) rather than claiming all
   targets received the prompt; a broadcast that reached nobody is an error."
  [host {:keys [prompt scope project_id _caller_id] :as params}]
  (let [scope (or scope "children")]
    (or (param-refusal params)
        (try
          (let [rows     ((:all-slaves host))
                parent   (lineage-parent rows _caller_id scope)
                beat-ids (pulse-beats host parent)
                ids      (recipients rows _caller_id scope project_id beat-ids)]
            (if (empty? ids)
              (mcp-error (empty-scope-message rows _caller_id scope))
              (deliver-broadcast {:host host :rows rows :ids ids
                                  :scope scope :prompt prompt})))
          (catch Exception e
            (mcp-error (str "Broadcast failed: " (exception-reason e))))))))

(defn- host-var [sym]
  (or (requiring-resolve sym)
      (throw (ex-info (str "Broadcast host unavailable: " sym) {:symbol sym}))))

(def host
  {:all-slaves (fn [] ((host-var 'hive-mcp.swarm.datascript.queries/get-all-slaves)))
   :dispatch (fn [id prompt]
               ((host-var 'hive-mcp.tools.agent.dispatch/handle-dispatch)
                {:agent_id id :prompt prompt}))
   ;; the lings `ss pulse parent=<parent>` shows alive: the process pulse,
   ;; which hears every ling that shouts, registered or not
   :beats (fn [parent]
            (->> ((host-var 'hive-agent.sixth-sense.api/pulse) {:receptor {:parent parent}})
                 (keep #(get % "agent"))))
   ;; a pulse-only ling has no registry row to dispatch to; it is told
   ;; through the hivemind nudge, as `ss reply to=<id>` does
   :nudge (fn [id prompt]
            ((host-var 'hive-mcp.tools.consolidated.hivemind/handle-nudge)
             {:agent_id id :message prompt}))})

(defn handle-broadcast [params]
  (handle-broadcast* host params))
