;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.api
  "The public surface of sixth-sense, and the CONTRACT the bb-mcp receptor
   is built against:

     (drain {:cursor long-or-nil :receptor map-or-nil})
       -> {:senses [Sense ...] :cursor long :epoch \"<uuid string>\"}

   Senses are the namespaced maps of hive-agent.sixth-sense.schema/Sense;
   `drain-wire` gives the same batch with each sense as the JSON-ready map
   {\"id\" \"class\" \"agent\" \"project\" \"parent\" \"text\" \"at\"} plus \"detail\"
   when the sense has one
   (class without namespace, e.g. \"ask\"). A nil cursor starts at the oldest
   retained sense; pass the returned cursor back to resume. A nil receptor
   uses the tuned one (`tune!`); an explicit receptor may use bare keys
   (:parent :projects :classes) and string classes.

   :epoch names the sense log the cursor belongs to. It is minted once when
   the log is created, so it is stable across drains of one log and NEW
   after any hive restart or log reset. A receptor that sees an epoch other
   than the one its cursor came from must reset its cursor (nil or 0) and
   drain again: cursors from another epoch are meaningless.

   Push: `listen!` registers a fn called after every stored sense, so a
   consumer wakes on arrival instead of polling `drain`.

   Lifecycle: `start!` attaches the collect sources to the process sensorium;
   `stop!` detaches them. Both idempotent. A source that found no host at
   `start!` is retried lazily (`ensure-attached!`, at most every
   `retry-interval-ms`) by every read, so a sensorium started before the host
   was up still comes to hear it. `status` reports all of it."
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.state :as state]
            [taoensso.timbre :as log]
            [hive-agent.sixth-sense.store :as sstore]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.sixth-sense.git-progress :as git-progress]
            [hive-agent.sixth-sense.host-pressure :as host-pressure]
            [hive-agent.loop.heavy-wait :as heavy-wait]
            [hive-agent.sixth-sense.orphan-jvm :as orphan-jvm]
            [hive-agent.sixth-sense.worktree-collision :as worktree-collision]
            [hive-agent.loop.budget.hivemind-judge :as hivemind-judge]
            [hive-agent.loop.budget.ask-port :as ask-port]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.sixth-sense.time-limits :as time-limits]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.sixth-sense.lineage :as lineage]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [malli.core :as m]
            [hive-agent.sixth-sense.silence :as silence]
            [hive-agent.loop.wave-wait :as wave-wait]))

(defn- sensorium [] (state/default-sensorium))

(declare ensure-attached! status)

;; =============================================================================
;; Reading
;; =============================================================================

(defn drain
  "THE receptor contract. See ns doc."
  ([] (drain {}))
  ([{:keys [cursor receptor limit]}]
   (ensure-attached!)
   (state/drain (sensorium)
                (when (number? cursor) (long cursor))
                (core/->receptor receptor)
                (when (number? limit) (long limit)))))

(defn drain-wire
  "`drain`, senses projected to their JSON keys."
  ([] (drain-wire {}))
  ([opts]
   (update (drain opts) :senses #(mapv core/sense->wire %))))

(defn recent
  ([] (recent {}))
  ([{:keys [limit receptor]}]
   (ensure-attached!)
   (state/recent (sensorium) (core/->receptor receptor)
                 (if (number? limit) (long limit) 20))))

(defn- beats
  "The pulse rows of sensorium `s` through `receptor`, each with what its
   ling's lease has left (hive-agent.sixth-sense.time-limits)."
  [s receptor]
  (time-limits/with-limits (state/beats s (core/->receptor receptor))
                           (ledger/entries) (System/currentTimeMillis)))

(defn pulse
  "Who is alive and working: one wire row per ling the sensorium heard from
   and that has not ended, through `receptor` (default: the tuned one).
   Reads only; consumes nothing, wakes nobody.
   -> [{\"agent\" \"state\" \"idle-ms\" (\"turn\" \"tools\" \"project\" \"task\"
        \"turns-left\" \"minutes-left\" \"context\")}]"
  ([] (pulse {}))
  ([{:keys [receptor]}]
   (ensure-attached!)
   (beats (sensorium) receptor)))

(defn raw-beats
  "Every beat the process pulse still holds (`state/raw-beats`): unlike `pulse`
   it names each ling's parent and run, and keeps the ended and the long silent
   ones. Reads only."
  []
  (ensure-attached!)
  (state/raw-beats (sensorium)))

(defn note-kill!
  "Tell the process pulse what a kill did to `agent-id`. `outcome` :aborting
   (abort asked, the loop has not exited) shows the ling as aborting;
   :aborted (killed) ends its beat. A stuck loop never shouts its own exit,
   so without this note its row read working until the pulse ttl. Consumes
   nothing, wakes nobody. Returns nil."
  [agent-id outcome]
  (state/note! (sensorium) {:agent-id   agent-id
                            :event-type outcome
                            :message    (str "agent kill: " (name outcome))}))

(defn note-heavy!
  "Tell the process pulse that `agent-id` waits on a heavy-run slot
   (`entry` :state :queued) or runs in one (:running): its beat reads
   queued-on-slot or heavy-running, so a ling that completes no turn while
   it waits is not read as stuck. Consumes nothing, wakes nobody. Returns nil."
  [agent-id {:keys [state slot slots reason]}]
  (state/note! (sensorium) {:agent-id   agent-id
                            :event-type (if (= :running state) :heavy-running :queued-on-slot)
                            :message    (str "heavy run " (if (= :running state)
                                                            (str "running in slot " slot "/" slots)
                                                            (str "queued-on-slot" (some->> reason name (str ": ")))))}))

;; The stall watchdog and the fence report heavy waits here.
(heavy-wait/set-reporter! (fn [agent entry] (note-heavy! agent entry)))

(defn note-wave-wait!
  "Tell the process pulse that `agent-id` waits in a `ling-wave collect` on a
   wave whose members progress (`entry` of hive-agent.loop.wave-wait/waiting):
   its beat reads waiting-on-wave, so a ling that completes no turn while it
   waits is not read as stuck. Consumes nothing, wakes nobody. Returns nil."
  [agent-id {:keys [wave-id idle-ms members]}]
  (state/note! (sensorium) {:agent-id   agent-id
                            :event-type :waiting-on-wave
                            :message    (str "waiting on wave " wave-id " (" (or members 0)
                                             " members, last progress " (or idle-ms 0) "ms ago)")}))

;; The stall watchdog reports a wave wait whose members still progress here.
(wave-wait/set-reporter! (fn [agent entry] (note-wave-wait! agent entry)))

(def ^:private slog-capacity
  "Every retained sense: the parent chain reads the whole log."
  Integer/MAX_VALUE)

(defn host-parents
  "{child parent} the host swarm registry records, or {} off-host or when
   the registry is unreadable. Boundary."
  []
  (try
    (if-let [all (requiring-resolve 'hive-mcp.swarm.datascript.queries/get-all-slaves)]
      (lineage/slave-parents (all))
      {})
    (catch Throwable t
      (log/debug t "[sixth-sense] swarm registry unreadable for lineage")
      {})))

(defn host-mail-port
  "The host's session mailbox (hive-mcp.nats.session-mailbox) as the `ss
   wait` mail port {:take! (fn [caller] -> [msg]) :park! (fn [caller ms])},
   resolved on every call so a host that mounts it later is picked up; each
   fn answers nothing (no mail, no park) off-host. Boundary."
  []
  (letfn [(host [sym] (try (requiring-resolve sym) (catch Throwable _ nil)))]
    {:take! (fn [caller]
              (if-let [f (host 'hive-mcp.nats.session-mailbox/take-for-caller!)]
                (f caller :wait)
                []))
     :park! (fn [caller ms]
              (if-let [f (host 'hive-mcp.nats.session-mailbox/park-for-caller!)]
                (f caller ms)
                (do (Thread/sleep (long ms)) false)))}))

(defn sense-port
  "The sense store a reader verb talks to, as a port map over sensorium `s`
   (default: the process one, resolved on every call so a port built at
   load time follows the current sensorium):
     :drain!   {:consumer id :cursor n? :limit n? :receptor m?}
               -> {:senses [Sense] :cursor n :epoch id :from n :hidden n
                   :orphans n}; consume-once per consumer id, the
               consumer's cursor is held here between calls.
     :recent   {:limit n? :receptor m?} -> [Sense]; reads, consumes nothing.
     :pulse    {:receptor m?} -> [pulse wire row]; reads, consumes nothing.
     :receptor caller-id-or-nil -> the receptor that reader tuned: a named
               caller's own (nil when it tuned none), the process-wide one
               for a caller without an id.
     :tune!    caller-id-or-nil, receptor -> the receptor set: a named
               caller's own, the process-wide one for a caller without an
               id. A parent of \"*\" (every parent) is a reader's notation:
               it is kept in a caller's own tuning and never stored in the
               process-wide receptor, where `drain` would match it
               literally and hear nothing.
     :parents  0-arity -> {child parent}: the parent chain a receptor's
               `agents` is closed under (the senses retained in the log,
               and for the process port the host swarm registry over them).
     :status   0-arity -> `status` (process port only).
   The process port retries unattached sources first (`ensure-attached!`)."
  ([]
   {:drain!   (fn [opts] (ensure-attached!) ((:drain! (sense-port (sensorium))) opts))
    :recent   (fn [opts] (ensure-attached!) ((:recent (sense-port (sensorium))) opts))
    :pulse    (fn [opts] (ensure-attached!) ((:pulse (sense-port (sensorium))) opts))
    :receptor (fn [caller] ((:receptor (sense-port (sensorium))) caller))
    :tune!    (fn [caller receptor] ((:tune! (sense-port (sensorium))) caller receptor))
    :parents  (fn [] (merge ((:parents (sense-port (sensorium)))) (host-parents)))
    :status   (fn [] (status))
    :unsilence! (fn [ids] (silence/restore! (silence/default-ports) ids))
    :mail     (host-mail-port)})
  ([s]
   {:drain!   (fn [{:keys [consumer cursor limit receptor]}]
                (state/drain-for! s consumer
                                  (when (number? cursor) (long cursor))
                                  (core/->receptor receptor)
                                  (when (number? limit) (long limit))))
    :recent   (fn [{:keys [limit receptor]}]
                (state/recent s (core/->receptor receptor)
                              (if (number? limit) (long limit) 20)))
    :pulse    (fn [{:keys [receptor]}]
                (beats s receptor))
    :receptor (fn [caller]
                (if caller (state/tuning s caller) (state/receptor s)))
    :tune!    (fn [caller receptor]
                (let [r (or (core/->receptor receptor) core/open-receptor)]
                  (if caller
                    (state/tune-for! s caller r)
                    (state/tune! s (cond-> r
                                     (= "*" (some-> (:receptor/parent r) str/trim))
                                     (dissoc :receptor/parent))))))
    :parents  (fn [] (lineage/sense-parents (state/recent s core/open-receptor slog-capacity)))}))

(defn tune!
  "Set the reader's receptor from loose input; nil re-opens it."
  [receptor]
  (state/tune! (sensorium) (or (core/->receptor receptor) core/open-receptor)))

(defn receptor [] (state/receptor (sensorium)))

;; =============================================================================
;; Pushing — listeners instead of polling
;; =============================================================================

(defn listen!
  "Push instead of poll: `(f sense)` runs after every sense the process
   sensorium stores, before any reader drains it. A consumer usually uses
   the call as a wake-up and then drains its own consume-once batch through
   `sense-port`, so a sense missed while it was not listening is still
   delivered. Same key replaces. Returns `key`."
  [key f]
  (state/listen! key f))

(defn unlisten! [key] (state/unlisten! key))

;; =============================================================================
;; Replying — pure routing decision, effects behind a port map
;; =============================================================================

(defn coordinator-pid
  "The Claude Code process id a coordinator id names, or nil when `to` is
   not one. bb-mcp stamps a session that is not a ling as
   `coordinator:<instance>`, the instance being its parent pid, the Claude
   Code process (bb-mcp.host.bb/session-id). Pure."
  [to]
  (when (string? to)
    (second (re-matches #"coordinator:(\d+)" (str/trim to)))))

(defn coordinator-token
  "The session token of ANY coordinator id, or nil when `to` is not one.
   bb-mcp stamps `coordinator:<pid>`, and the hive-mcp lane also spells a
   coordinator by the first eight hex digits of its Claude Code session id
   (`coordinator:72216f39`), optionally suffixed `-<project>`; a token never
   holds a dash, so the first dash ends it (hive-mcp.channel.audience/
   coordinator-session). Pure.
   -> {:token s :kind :pid | :session-prefix | :unknown}."
  [to]
  (when (string? to)
    (when-let [token (second (re-matches #"coordinator:([^-\s]+)(?:-\S*)?" (str/trim to)))]
      {:token token
       :kind  (cond (re-matches #"\d+" token)         :pid
                    (re-matches #"[0-9a-f]{8}" token) :session-prefix
                    :else                             :unknown)})))

(defn reply-route
  "Where a reply to `to` goes. Pure.
   - `to` names a pending ask (the id of an :sense/ask)        -> :respond
   - `to` names an ask that EXPIRED unanswered (`expired-ask`) -> :expired
   - `to` is a coordinator id (`coordinator:<pid>`)            -> :coordinator
   - `to` is a hive-agent ling with no live run (`run-state`)  -> :refuse
   - otherwise `to` is an agent id                             -> :nudge
   A nudge to a hive-agent ling is a dispatch, and a dispatch to a ling whose
   run has ended starts a NEW run under its name, in its old worktree. A
   reply is a message, never a restart, so an ended run refuses it.
   An expired ask id is not an agent id: nudging it would only fail, and
   the answer (often a turn grant) would be lost without a word.
   `expired-ask` is (fn [id] -> info or nil); a map works. `run-state` is
   (fn [agent-id] -> run-state map or nil); nil (an unknown agent, or a host
   that cannot say) keeps the plain nudge."
  ([pending-ask? to] (reply-route pending-ask? (constantly nil) to))
  ([pending-ask? run-state to] (reply-route pending-ask? (constantly nil) run-state to))
  ([pending-ask? expired-ask run-state to]
   (reply-route pending-ask? expired-ask (constantly nil) run-state to))
  ([pending-ask? expired-ask known-ask run-state to]
   (reply-route pending-ask? expired-ask known-ask (constantly nil) run-state to))
  ([pending-ask? expired-ask known-ask agent-asks run-state to]
   (cond
     (pending-ask? to) :respond
     (some? ((or expired-ask (constantly nil)) to)) :expired
     (some? ((or known-ask (constantly nil)) to)) :gone
     ;; any coordinator id, pid or session-id prefix: a coordinator is a
     ;; Claude Code session, never a ling, so a nudge cannot reach it
     ;;.
     (#{:pid :session-prefix} (:kind (coordinator-token to))) :coordinator
     ;; an agent waiting on its own ask is answered, never nudged: the ask
     ;; would time out while the asker waits. Answering restarts nothing,
     ;; so it goes before the ended-run refusal (whose run state may lag).
     (seq ((or agent-asks (constantly nil)) to)) :respond-agent
     (let [{:keys [spawn-mode live?]} (run-state to)]
       (and (= :hive-agent spawn-mode) (false? live?))) :refuse
     :else :nudge)))

(defn ask-time
  "When pending ask entry `ask` was asked (epoch ms), or 0. The hivemind
   ask stores :asked-at, the budget ask port :timestamp. Pure."
  [ask]
  (let [t (or (:asked-at ask) (:timestamp ask))]
    (if (number? t) (long t) 0)))

(defn agent-pending-asks
  "The pending asks `agent` asked, read off the host ask table `asks`
   ({ask-id entry}), oldest first, each as its entry (no chan) plus
   :ask-id. Pure."
  [asks agent]
  (when (and (string? agent) (not (str/blank? agent)))
    (->> asks
         (keep (fn [[id entry]]
                 (when (= agent (some-> (:agent-id entry) str))
                   (assoc (dissoc entry :response-chan) :ask-id (str id)))))
         (sort-by (juxt ask-time :ask-id))
         vec)))

(defn- id-str [v]
  (cond (map? v) (id-str (:slave/id v))
        (string? v) (when-not (str/blank? v) v)
        (keyword? v) (name v)
        (some? v) (str v)
        :else nil))

(defn slave->run-state
  "A host swarm-registry slave row as the run state a reply is routed by,
   or nil for no row. `live?` (fn [agent-id] -> bool) is the process-wide
   live-run claim (hive-agent.loop.run-guard): the registry's :slave/status
   says :idle both before a first run and after a finished one, so it is
   reported, never trusted. Pure over `live?`."
  [live? slave]
  (when-let [agent (id-str (:slave/id slave))]
    {:agent           agent
     :spawn-mode      (some-> (:ling/spawn-mode slave) keyword)
     :live?           (boolean (live? agent))
     :registry-status (some-> (:slave/status slave) keyword)
     :parent          (id-str (or (:slave/parent slave) (:slave/parent-id slave)))
     :cwd             (:slave/cwd slave)}))

(defn run-ended-refusal
  "The typed error a reply to `to`, whose run has ended, answers with. The
   way back is a new spawn that resumes the ended run (`agent spawn`
   resume={run_id}); a dispatch to the ended ling is refused too. Pure."
  [to {:keys [registry-status parent run-id]}]
  (let [resume (str "`agent spawn` with resume={run_id: " (or run-id "<run_id>") "} under a new name")]
    (cond->
     {:ok              false
      :routed          :refused
      :error/type      :reply/run-ended
      :to              to
      :run-state       :ended
      :registry-status registry-status
      :parent          parent
      :error           (str "ling " to " has no live run (its run ended; registry status "
                            (if registry-status (name registry-status) "unknown")
                            "), so the reply was not delivered and nothing was restarted. "
                            (if parent
                              (str "Send it to its parent coordinator " parent
                                   ", which can continue the run with " resume ".")
                              (str "It has no recorded parent; continue the run with " resume ".")))}
      run-id (assoc :run-id run-id :resume {:run_id run-id}))))

(defn- grant-turns
  "The turns a reply grants, or nil when it is not a grant. A bare `grant`
   takes the turns the ask requested. Pure."
  [message info]
  (let [{:keys [decision turns]} (hivemind-judge/parse-answer message)]
    (when (= :grant decision)
      (some-> (or turns (:requested info)) long))))

(defn- resume-hint [run-id]
  (str "`agent spawn` with resume={run_id: " (or run-id "<run_id>") "} under a new name"))

(defn- late-grant-reply
  "The answer to a grant of `n` turns for an expired ask, from what the live run
   answered to it (`g`, grant-to-loop!): the turns and minutes it really got. A
   run that is on its last call names itself, so that it can be continued. Pure."
  [base {:keys [agent n expiry]} {:keys [run-id max-turns turns minutes] :as g}]
  (if (:ok g)
    (let [given (or turns n)]
      (cond-> {:ok true :routed :late-grant :expired true :to (:to base) :agent agent
               :granted given :run-state :live
               :note (str expiry "; ling " agent " is still running, so "
                          (if (= n given) (str "the grant of " n " turns") (str given " of " n " turns"))
                          (when minutes (str " and " minutes " min"))
                          (if (= n given) " was" " were") " applied to its run directly")}
        max-turns (assoc :max-turns max-turns)
        minutes   (assoc :minutes minutes)))
    (cond-> (assoc base :error (str expiry "; ling " agent " is still running, but the grant of "
                                    n " turns could not be applied: "
                                    (or (:error g) (some-> (:reason g) name) "refused")
                                    (when run-id
                                      (str ". Continue it once it has ended: " (resume-hint run-id)))))
      run-id (assoc :run-id run-id :resume {:run_id run-id}))))

(defn expired-ask-reply
  "The answer to a reply sent to `to`, an ask that expired unanswered
   (`info`, as hive-agent.loop.budget.ask-port remembers it). It always says
   the ask expired. A turn grant for a ling whose run is still live is applied
   to that run through `grant!` (fn [agent n] -> {:ok bool :max-turns n
   :error str}); anything else is refused with the way to reach the ling. An
   ended run is never restarted. Pure over its fns."
  [{:keys [run-state grant!]} to message info]
  (let [agent   (:agent-id info)
        rs      (when agent ((or run-state (constantly nil)) agent))
        live?   (:live? rs)
        n       (grant-turns message info)
        expiry  (str "ask " to " expired unanswered"
                     (when-let [t (:expired-at info)] (str " at " (java.time.Instant/ofEpochMilli t)))
                     " (silence is a denial, so the run went on without the turns it asked for)")
        base    (cond-> {:ok false :routed :expired :error/type :reply/ask-expired
                         :to to :agent agent :expired true :ask info}
                  (false? live?) (assoc :run-state :ended)
                  (true? live?)  (assoc :run-state :live))]
    (cond
      (and (true? live?) n grant!)
      (late-grant-reply base {:agent agent :n n :expiry expiry} (grant! agent n))

      (true? live?)
      (assoc base :error (str expiry "; ling " agent " is still running. To give it turns, reply "
                              "`grant <n>` to this ask id again; to message it, reply to its "
                              "agent id " agent " instead."))

      (false? live?)
      (cond-> (assoc base :error (str expiry "; ling " agent " has no live run either, so nothing "
                                      "was delivered and nothing was restarted. Continue the run with "
                                      (resume-hint (:run-id rs)) "."))
        (:run-id rs) (assoc :run-id (:run-id rs) :resume {:run_id (:run-id rs)}))

      :else
      (assoc base :error (str expiry "; the state of ling " (or agent "<unknown>")
                              " is unknown, so nothing was delivered."
                              (when agent (str " Reply to its agent id " agent " to reach it.")))))))

(defn heard-ask
  "The ask the sense log heard under id `to` (an :sense/ask whose :sense/id
   or detail :ask-id is `to`), newest first, as {:agent :parent :project
   :text :at}, or nil. Pure over `senses`."
  [senses to]
  (when (and (string? to) (not (str/blank? to)))
    (some (fn [s]
            (when (and (= :sense/ask (:sense/class s))
                       (or (= to (:sense/id s)) (= to (get-in s [:sense/detail :ask-id]))))
              {:agent   (:sense/agent s)
               :parent  (:sense/parent s)
               :project (:sense/project s)
               :text    (:sense/text s)
               :at      (:sense/at s)}))
          (reverse (vec senses)))))

(defn- reach-hint
  "How to reach `agent` (and its `parent`) without the ask. Pure."
  [agent parent]
  (str "Reach the asker directly: `swarm inbox send to=" agent " body=...`, or an addressed "
       "`hivemind shout` naming " agent
       (when parent (str "; or its parent coordinator " parent " (`ss reply to=" parent "`)"))
       ". If the asker already exited (an ask does not keep its ling parked), its work continues "
       "from its recorded run: spawn a ling with resume={run_id: <the asker's run id, `transcript runs`>} "
       "and put this reply in resume.prompt."))

(defn gone-ask-reply
  "The answer to a reply sent to `to`, an ask the sense log heard (`info`,
   `heard-ask`) that the host no longer holds pending: it timed out, was
   answered elsewhere, or the process that held it restarted. Routed as an
   ask, never nudged (the ask id names no agent). Nothing is delivered;
   the error names the asker and how to reach it. Pure."
  [to {:keys [agent parent] :as info}]
  {:ok         false
   :routed     :ask
   :error/type :reply/ask-gone
   :to         to
   :agent      agent
   :parent     parent
   :ask        info
   :error      (str "ask " to " from " (or agent "<unknown agent>")
                    " is no longer pending (it timed out unanswered, was answered elsewhere, "
                    "or the process holding it restarted), so the reply was not delivered and "
                    "nothing was nudged. " (reach-hint (or agent "<agent>") parent))})

(defn unknown-target-reply
  "`outcome`, a failed nudge to `to`, retyped when the host could not find
   `to` as an agent either: `to` is then neither a pending ask, a heard ask
   nor a live agent, and the answer says so. Pure."
  [to outcome]
  (if (and (false? (:ok outcome))
           (re-find #"(?i)not found" (str (:error outcome))))
    (assoc outcome
           :error/type :reply/unknown-target
           :to to
           :error (str "`" to "` is neither a pending ask, an ask in the retained sense log, "
                       "a coordinator id nor a known agent (" (:error outcome) "). "
                       "Find the sense with `ss recent` and reply to its `agent`, or to the "
                       "`id` of a pending ask."))
    outcome))

(defn agent-ask-reply
  "Answer a reply sent to agent id `to` that has pending asks (`asks`, oldest
   first, `agent-pending-asks`): the asker is parked on its ask, so a nudge
   would leave the ask to time out while it waits. The newest ask is
   resolved through `respond!`; when there are several the answer says
   which one and lists the others still open. Should the respond fail (the
   ask was answered or expired in between) the message is nudged instead,
   as before, and the answer says so. Always carries :ask-id, the ask
   answered (nil when none was). Pure over its fns."
  [{:keys [respond! nudge!]} to message asks]
  (let [asks   (vec asks)
        ask-id (:ask-id (peek asks))
        n      (count asks)
        others (mapv :ask-id (pop asks))
        r      (respond! ask-id message)]
    (if (:ok r)
      (cond-> (assoc r :routed :respond :to to :agent to :ask-id ask-id :via :agent-id
                     :pending-asks n)
        (> n 1) (assoc :open-asks others
                       :note (str "agent " to " had " n " pending asks; answered the newest, "
                                  ask-id ". Still open: " (str/join ", " others)
                                  ". Reply to an ask id to answer a specific one.")))
      (assoc (unknown-target-reply to (nudge! to message))
             :to to :ask-id nil :pending-asks n
             :note (str "agent " to "'s pending ask " ask-id " could not be answered ("
                        (or (:error r) "it was answered or expired in between")
                        "), so the message was nudged instead")))))

(def ^:private successor-suffix
  ;; What a resume appends to a ling's name: a generation (-wg<N>, a<k>), the
  ;; older await wake (-w-<awaiter 8>-<attempt>) or a respawn (-r<n>),
  ;; possibly chained. hive-mcp.await.lineage names the successors.
  #"(?:-w-[A-Za-z0-9]{1,8}-\d+|-wg\d+(?:a\d+)?|-r\d+)+")

(defn successor-of?
  "True when agent id `candidate` names a resume of `original`: `original`
   followed by one or more resume suffixes (-w-<await>-<n>, -r<n>). Pure."
  [original candidate]
  (boolean
   (and (string? original) (string? candidate)
        (not (str/blank? original))
        (> (count candidate) (count original))
        (str/starts-with? candidate original)
        (re-matches successor-suffix (subs candidate (count original))))))

(defn- reachable? [{:keys [live? spawn-mode registry-status]}]
  (or (true? live?)
      (and (some? spawn-mode) (not= :hive-agent spawn-mode) (some? registry-status)
           (not (contains? #{:terminated :dead :error :killed :stale} registry-status)))))

(defn pick-successor
  "The live successor of `original` among `candidates` (run-state maps, each
   with :agent), or nil. A candidate must name a resume of `original`
   (`successor-of?`), be reachable (a live run, or a ling of another spawn
   mode still registered) and carry the same lineage: when both parents are
   known they agree. Among several the latest resume wins (the longest
   name, then the greatest). Pure."
  [original parent candidates]
  (->> candidates
       (filter #(successor-of? original (:agent %)))
       (filter reachable?)
       (filter #(or (nil? parent) (nil? (:parent %)) (= parent (:parent %))))
       (sort-by (juxt (comp count :agent) :agent))
       last))

(defn successor-target
  "When failed reply `r` to `to` may be forwarded to a successor, the ended
   agent it was about and its parent: the ask expired (its run not live),
   the ask is gone, the run ended, or the agent id is unknown. nil
   otherwise. Pure."
  [to r]
  (when (false? (:ok r))
    (case (:error/type r)
      :reply/ask-expired    (when-not (= :live (:run-state r))
                              (when (:agent r)
                                {:agent (:agent r) :parent (get-in r [:ask :parent-id])}))
      :reply/ask-gone       (when (:agent r) {:agent (:agent r) :parent (:parent r)})
      :reply/run-ended      {:agent to :parent (:parent r)}
      :reply/unknown-target {:agent to :parent nil}
      nil)))

(defn nudge-outcome
  "A host nudge answer (an MCP result map) as a reply outcome. A result the
   host marked :isError is not ok, and its text is the error. The host's
   mcp-error is the flat {:type \"text\" :text .. :isError true}; a wrapped
   {:content [{:text ..}]} answer is read too. Pure."
  [result]
  (if (:isError result)
    {:routed :nudge :ok false
     :error  (or (:text result)
                 (some-> result :content first :text)
                 "hive-mcp nudge failed")}
    {:routed :nudge :ok true :result result}))

(defn grant-to-loop!
  "Raise the turn lease of the live agentic loop `lp` by `n` turns, the
   way a coordinator's constrain! does (an :external grant, clamped to the
   hard cap). -> {:ok bool :max-turns n :turns <given> :minutes <given, when
   any> :error str}."
  [lp n]
  (try
    (if-not (agentic/agentic-loop? lp)
      {:ok false :error "the live run is not an agentic loop that takes constraints"}
      (let [cur (some-> (agentic/cost lp) :budget :granted long)]
        (if-not cur
          {:ok false :error "the live run carries no turn lease"}
          (let [r (agentic/constrain! lp {:max-turns (+ cur (long n))})]
            (if (:applied? r)
              (merge {:ok true :turns (- (long (:max-turns r (+ cur (long n)))) cur)}
                     (select-keys r [:max-turns :minutes]))
              (cond-> {:ok false :error (str "constrain! refused: "
                                             (some-> (:reason r) name)
                                             (when-let [m (:max-turns r)] (str " (lease stays at " m ")")))}
                (= :run-is-on-its-last-call (:reason r)) (assoc :run-id (:run-id r))))))))
    (catch Throwable t
      {:ok false :error (str "constrain! threw: " (ex-message t))})))

(defn claude-session
  "The live Claude Code session a coordinator token names, from Claude Code's
   own `<claude-home>/sessions/<pid>.json` (claude-home: $CLAUDE_CONFIG_DIR,
   else ~/.claude): {:pid :session-id :name :cwd :kind}, or nil when there is
   no such file or the process is gone (a stale file is not a session).
   A token of digits is the pid (the file name); any other token is a
   session-id prefix (`coordinator:72216f39`), matched against every live
   session file, and answers only when exactly one live session starts with
   it, so a prefix never picks one of two sessions at random."
  ([token] (claude-session (or (not-empty (System/getenv "CLAUDE_CONFIG_DIR"))
                               (str (System/getProperty "user.home") "/.claude"))
                           #(.isPresent (java.lang.ProcessHandle/of (long %)))
                           token))
  ([claude-home alive? token]
   (let [read-one (fn [^java.io.File f pid]
                    (try
                      (when (and (.isFile f) (alive? (Long/parseLong (str pid))))
                        (let [m (json/read-str (slurp f) :key-fn keyword)]
                          (cond-> {:pid (str pid) :session-id (:sessionId m) :name (:name m) :cwd (:cwd m)}
                            (:kind m) (assoc :kind (:kind m)))))
                      (catch Exception e
                        (log/debug "[sixth-sense] claude session unreadable" {:file (str f) :error (ex-message e)})
                        nil)))
         token    (some-> token str str/trim not-empty)]
     (cond
       (nil? token) nil
       (re-matches #"\d+" token)
       (read-one (io/file claude-home "sessions" (str token ".json")) token)
       :else
       (let [files (some->> (.listFiles (io/file claude-home "sessions"))
                            (filter #(re-matches #"\d+\.json" (.getName ^java.io.File %))))
             hits  (->> files
                        (keep #(read-one % (str/replace (.getName ^java.io.File %) #"\.json$" "")))
                        (filter #(str/starts-with? (str (:session-id %)) token))
                        vec)]
         (when (= 1 (count hits)) (first hits)))))))

(def ^:private ack-defaults
  "How long `coordinator-reply` waits for the hive-tmux say job to end, and
   how often it looks. Bounded: a pane that is working holds the job in
   :wait-idle for as long as its turn takes, so the reply answers :queued
   rather than block on it."
  {:ack-wait-ms 5000 :ack-poll-ms 100})

(defn await-job
  "The say job `job` once it has ended (:done | :skipped | :failed), or its
   last state when `:ack-wait-ms` ran out first. Polls `tmux-job` (fn
   [job-id] -> job map or nil) every `:ack-poll-ms`. `now-ms` and `sleep!`
   are injectable so a test runs it without a clock. A job the registry no
   longer knows keeps the last state seen."
  [{:keys [tmux-job now-ms sleep! ack-wait-ms ack-poll-ms]} job]
  (let [now-ms   (or now-ms #(System/currentTimeMillis))
        sleep!   (or sleep! #(Thread/sleep (long %)))
        wait     (long (or ack-wait-ms (:ack-wait-ms ack-defaults)))
        poll     (long (or ack-poll-ms (:ack-poll-ms ack-defaults)))
        deadline (+ (now-ms) wait)
        ended?   #(contains? #{:done :skipped :failed} (:status %))]
    (if (or (nil? tmux-job) (nil? (:job-id job)))
      job
      (loop [j job]
        (cond
          (ended? j) j
          (>= (now-ms) deadline) j
          :else (do (sleep! poll)
                    (recur (or (tmux-job (:job-id j)) j))))))))

(defn job-delivery
  "What a hive-tmux say job's state says about delivery. Pure.
   :done -> :sent; :skipped -> :skipped with its :reason (:pending-human-input
   when unsent text stands at the prompt, :busy); :failed -> :failed with its
   :reason; still :queued or :running -> :queued (not yet delivered; reason
   :busy when it is waiting for the pane to go idle)."
  [job]
  (let [waiting-idle? (= :wait-idle (:step (last (:steps job))))]
    (case (:status job)
      :done    {:delivery :sent}
      :skipped {:delivery :skipped :reason (or (:reason job) :unknown)}
      :failed  {:delivery :failed :reason (or (:reason job) :unknown)}
      (cond-> {:delivery :queued}
        waiting-idle? (assoc :reason :busy)))))

(defn human-reason-note
  "Why a say job skipped for a human's sake, as the clause a not-delivered
   reply appends, or nil for any other REASON. hive-tmux's human-draft guard
   (S3) names the two cases :human-typing (unsent text at the prompt) and
   :open-dialog (a menu, a permission dialog or a :waiting session);
   :pending-human-input is the name a hive-tmux before S3 gave the first."
  [reason]
  (case reason
    (:human-typing :pending-human-input)
    ", because unsent text stands on the pane's prompt line and nothing is typed over it"
    :open-dialog
    (str ", because a dialog is open on the pane (a menu, a permission prompt, or the session waits on a human)"
         " and nothing is typed into it; answer it with `swarm tmux answer`")
    nil))

(def ^:private coordinator-unreachable
  {:ok false :delivered? false :routed :coordinator :error/type :reply/coordinator-unreachable})

(defn- session-words
  "How a coordinator reply names the Claude Code `session` behind `to`:
   :label opens every refusal, :hint names the SendMessage route. Pure."
  [to session]
  (let [shown (or (:name session) (:session-id session))]
    {:label (str to " is Claude Code session \"" shown "\""
                 (when-let [sid (:session-id session)] (str " (session id " sid ")")))
     :hint  (str "Use SendMessage to \"" shown "\".")}))

(defn- started-job
  "The job a `swarm tmux say` answer `r` started, or nil when it started
   none (an :error answer, or a job map that is itself a refusal). Pure."
  [r]
  (when (and (map? r) (map? (:ok r)) (not (:error (:ok r))))
    (:ok r)))

(defn- no-session-reply
  "The refusal for coordinator id `to` whose token (`coordinator-token`)
   names no live Claude Code session. Pure."
  [to {:keys [token kind]}]
  (let [what (if (= :pid kind) (str "pid " token) (str "session id " token "*"))]
    (assoc coordinator-unreachable :to to :reason :no-session
           :error (str to " is a coordinator (a Claude Code session, " what "), not a ling, so it has no "
                       "Emacs/vterm buffer to nudge; and no live Claude Code session was found for "
                       what (if (= :pid kind)
                              (str " (no sessions/" token ".json)")
                              " (no single live sessions/<pid>.json whose sessionId starts with it)")
                       ". Nothing was sent. Reach it with SendMessage, or `swarm tmux panes` "
                       "to find its pane and `swarm tmux say pane=<pane> text=...`."))))

(defn- tmux-absent-reply
  "The refusal for a coordinator `session` reached while hive-tmux is not
   mounted. Pure."
  [to session]
  (let [{:keys [label hint]} (session-words to session)]
    (assoc coordinator-unreachable :to to :session session :reason :hive-tmux-absent
           :error (str label "; ss reply reaches a coordinator through its tmux pane, but hive-tmux is not "
                       "mounted. Nothing was sent. " hint))))

(defn- no-job-id-reply
  "The refusal when the last say try started a job that carries no job id:
   nothing proves the message was queued. Pure."
  [to session tries]
  (let [{:keys [label hint]} (session-words to session)]
    (assoc coordinator-unreachable :to to :session session :tmux (peek tries) :reason :no-job-id
           :error/type :reply/coordinator-not-delivered
           :error (str label ": `swarm tmux say` answered without a job id, so nothing proves "
                       "the message was queued; treat it as NOT delivered. " hint))))

(defn- no-pane-reply
  "The refusal when no say try started a job: the first try's answer is
   reported; a pane already running a job reads :busy and :skipped, any
   other refusal :no-pane. Pure."
  [to session tries]
  (let [{:keys [label hint]} (session-words to session)
        why   (or (first tries) {:error :tmux/no-ref})
        code  (or (:error why) (some-> why :ok :error) why)
        busy? (= :already-running code)]
    (cond-> (assoc coordinator-unreachable :to to :session session :tmux why
                   :reason (if busy? :busy :no-pane)
                   :error (str label ", but it has no tmux pane `swarm tmux say` could reach ("
                               (pr-str code) "). Nothing was sent. " hint))
      busy? (assoc :delivery :skipped))))

(defn- queued-delivery
  "A say job still queued or running when the wait ran out: ok, not
   delivered, with a note on how to follow it. Pure."
  [out {:keys [job-id reason hint]}]
  (assoc out :ok true :delivered? false
         :note (str "NOT delivered yet: the say job " job-id " is still "
                    (name (or (:status (:job out)) :queued))
                    (when (= :busy reason) " (waiting for the pane to go idle)")
                    ". Poll `swarm tmux job job_id=" job-id
                    "` for the outcome; do not resend while it runs. If it ends "
                    "skipped or failed: " hint)))

(defn- undelivered
  "A say job that ended skipped or failed: not ok, not delivered. Pure."
  [out {:keys [job-id delivery reason label hint]}]
  (assoc out :ok false :delivered? false :error/type :reply/coordinator-not-delivered
         :error (str label ": the say job " job-id " was " (name delivery)
                     " (" (name (or reason :unknown)) ")"
                     (human-reason-note reason)
                     "; the message was NOT delivered. " hint)))

(def ^:private delivery-outcomes
  "The answer for each `job-delivery` :delivery; any other delivery
   (:skipped, :failed) is `undelivered`."
  {:sent   (fn [out _] (assoc out :ok true :delivered? true))
   :queued queued-delivery})

(defn- job-reply
  "The answer for the say job `job0` started, read in its awaited state
   `job` (`await-job`), as :delivery (`job-delivery`):
     :sent    -> :ok true  :delivered? true
     :queued  -> :ok true  :delivered? false (still waiting on the pane;
                 poll `swarm tmux job job_id=<id>`; do not resend)
     :skipped -> :ok false :delivered? false, with :reason
                 (:human-typing, :open-dialog, :busy; :pending-human-input
                 from a hive-tmux before S3) and the SendMessage hint
     :failed  -> :ok false :delivered? false, likewise. Pure."
  [to session job0 job]
  (let [{:keys [delivery reason]} (job-delivery job)
        job-id (or (:job-id job) (:job-id job0))
        out    (cond-> {:routed :tmux :to to :session session :job job :job-id job-id
                        :delivery delivery}
                 reason (assoc :reason reason))]
    ((get delivery-outcomes delivery undelivered)
     out (assoc (session-words to session) :job-id job-id :delivery delivery :reason reason))))

(defn- say-reply
  "The answer once the say `tries` are made: no job started -> no pane; a
   job without an id -> not delivered; else the awaited `job`. Pure."
  [to session tries job]
  (let [job0 (started-job (peek tries))]
    (cond
      (nil? job0)           (no-pane-reply to session tries)
      (nil? (:job-id job0)) (no-job-id-reply to session tries)
      :else                 (job-reply to session job0 job))))

(defn- say-tries!
  "Submit `message` to the pane of `session` by session id, then by name,
   stopping at the first try that started a job: the answers in order."
  [tmux-say! session message]
  (reduce (fn [acc ref]
            (if (started-job (peek acc)) acc (conj acc (tmux-say! ref message))))
          [] (distinct (remove nil? [(:session-id session) (:name session)]))))

(defn coordinator-reply
  "The answer to a reply sent to coordinator id `to`, a Claude Code session
   (often in tmux, often a bg session with no Emacs buffer), never a ling: a
   nudge would go through agent dispatch and fail with \"no live Claude
   buffer\", or answer ok while nothing lands. The message is submitted to the session's tmux
   pane, the route `swarm tmux say` takes: by session id first, then by
   session name, stopping at the first pane that took it (`say-tries!`).
   A coordinator id is `coordinator:<pid>` or `coordinator:<first 8 hex of
   the session id>` (`coordinator-token`); both resolve to the live session
   through `:coordinator-session`. Never ok without a say job id (:job-id);
   the job is awaited (bounded, `await-job`) and :delivery reports what
   happened (`job-reply`). Every failure carries :reason: :no-session,
   :hive-tmux-absent, :no-pane, :busy, :no-job-id, or the job's own, and
   names the route that does work (SendMessage to the session).
   Port fns: :coordinator-session (fn [token] -> {:pid :session-id :name
   :cwd} or nil, `claude-session`); :tmux-say! (fn [pane-ref text] -> {:ok
   job} | {:error kw ...}), absent without hive-tmux; :tmux-job (fn [job-id]
   -> job map or nil); :ack-wait-ms / :ack-poll-ms / :now-ms / :sleep!."
  [{:keys [coordinator-session tmux-say!] :as port} to message]
  (let [{:keys [token] :as tok} (coordinator-token to)
        session (when (and coordinator-session token) (coordinator-session token))]
    (cond
      (nil? session)   (no-session-reply to tok)
      (nil? tmux-say!) (tmux-absent-reply to session)
      :else
      (let [tries (say-tries! tmux-say! session message)
            job0  (started-job (peek tries))
            job   (when (:job-id job0) (await-job port job0))]
        (say-reply to session tries job)))))

(defn host-respond
  "The port fn that answers a pending host ask as `by` (\"coordinator\" when
   nil): (fn [ask-id text] -> outcome). The host tells the asker's spawner how
   the ask was answered, unless the spawner is the one named here."
  [by]
  (let [respond (try (requiring-resolve 'hive-mcp.hivemind.messaging/respond-ask!)
                     (catch Throwable _off-host nil))]
    (fn [id msg]
      (if respond
        {:routed :respond :ok (boolean (respond id msg :by (or by "coordinator")))}
        {:routed :respond :ok false :error "hive-mcp messaging absent"}))))

(defn host-reply-port
  "The hive-mcp functions a reply is routed to, as a port map. Absent host ->
   functions that report it. :run-state reads the host swarm registry row and
   this process's live-run claim (`run-guard/live`), plus the run id and
   parent the ling's ended run left (hive-agent.loop.finished-runs).
   :expired-ask reads the asks the budget ask port saw expire unanswered;
   :grant! raises a live run's lease (`grant-to-loop!`)."
  []
  (let [rr (fn [s] (try (requiring-resolve s) (catch Throwable _off-host nil)))
        asks (rr 'hive-mcp.hivemind.state/pending-asks)
        nudge (rr 'hive-mcp.tools.consolidated.hivemind/handle-nudge)
        get-slave (rr 'hive-mcp.swarm.datascript.queries/get-slave)
        say (rr 'hive-tmux.claude.registry/say-cmd)
        tmux-job (rr 'hive-tmux.claude.compact/job)]
    {:coordinator-session claude-session
     :tmux-job     (when tmux-job
                     (fn [job-id]
                       (try (tmux-job job-id)
                            (catch Throwable _ nil))))
     :tmux-say!    (when say
                     (fn [ref text]
                       (try (say {:pane ref :text text})
                            (catch Throwable t {:error :tmux/say-threw :cause (ex-message t)}))))
     :pending-ask? (fn [id] (boolean (and asks (contains? @@asks id))))
     :agent-asks   (fn [agent] (when asks (agent-pending-asks @@asks agent)))
     :successors   (fn [agent]
                     (when-let [all (rr 'hive-mcp.swarm.datascript.queries/get-all-slaves)]
                       (try (->> (all)
                                 (filter #(successor-of? agent (id-str (:slave/id %))))
                                 (keep #(slave->run-state (fn [a] (some? (run-guard/live a))) %))
                                 vec)
                            (catch Throwable t
                              (log/debug t "[sixth-sense] swarm registry unreadable")
                              nil))))
     :expired-ask  (fn [id] (get @ask-port/expired-asks id))
     :known-ask    (fn [id] (try (heard-ask (state/recent (sensorium) core/open-receptor 512) id)
                                 (catch Throwable _ nil)))
     :run-state    (fn [id]
                     (when get-slave
                       (try (when-let [rs (slave->run-state #(some? (run-guard/live %)) (get-slave id))]
                              (let [{:keys [run-id parent-id]} (finished/lookup id)]
                                (cond-> rs
                                  run-id (assoc :run-id run-id)
                                  (and parent-id (nil? (:parent rs))) (assoc :parent parent-id))))
                            (catch Throwable t
                              (log/debug t "[sixth-sense] swarm registry unreadable")
                              nil))))
     :grant!       (fn [agent n]
                     (if-let [lp (run-guard/live agent)]
                       (grant-to-loop! lp n)
                       {:ok false :error (str "ling " agent " has no live run in this process")}))
     :respond!     (host-respond nil)
     :nudge!       (fn [agent msg]
                     (if nudge
                       (nudge-outcome (nudge {:agent_id agent :message msg}))
                       {:routed :nudge :ok false :error "hive-mcp hivemind nudge absent"}))}))

(declare reply!)

(defn successor-reply
  "`r`, the answer to a reply to `to` sent with deliver_to_successor, when
   it could not reach `to` (`successor-target`: the ask expired or is gone,
   the run ended, the agent is unknown): the text is forwarded to the live
   successor of that agent with the same lineage (`pick-successor` over
   `:successors`, (fn [agent] -> [run-state])), through `reply!` itself, so
   a successor waiting on an ask has it answered. The answer is the
   forward's, plus :routed :successor, :successor, :original (the first
   answer, `r`) and :resume (what `r` named). With no successor `r` is
   returned with :successor nil and a note saying so. Any other `r` is
   returned unchanged. Pure over the port's fns."
  [{:keys [successors] :as port} {:keys [to message]} r]
  (if-let [{:keys [agent parent]} (successor-target to r)]
    (let [succ (pick-successor agent parent ((or successors (constantly nil)) agent))]
      (if-let [target (:agent succ)]
        (let [fwd (reply! port {:to target :message message})]
          (cond-> (assoc fwd :routed :successor :to to :successor target
                         :forwarded-route (:routed fwd)
                         :original (dissoc r :result)
                         :note (str "ling " agent " could not take the reply ("
                                    (some-> (:error/type r) name) "); forwarded to its live successor "
                                    target (when parent (str " (same parent " parent ")"))))
            (:resume r) (assoc :resume (:resume r))))
        (assoc r :successor nil
               :note (str "deliver_to_successor: no live successor of " agent
                          " (a resume named " agent "-w-<await>-<n> or " agent "-r<n>"
                          (when parent (str " under parent " parent)) ") was found; nothing was forwarded"))))
    r))

(defn reply!
  "Answer a sense: an ask id gets a hivemind respond, an agent id a nudge,
   a coordinator id (`coordinator:<pid>`, a Claude Code session) its tmux
   pane (`coordinator-reply`), never a nudge.
   A hive-agent ling whose run has ended is refused (`run-ended-refusal`):
   nothing is nudged, dispatched or restarted. An ask id that EXPIRED
   unanswered is answered by `expired-ask-reply`: the answer says so, and a
   turn grant still reaches the ling when its run is live. A reply that went
   out marks the sense it answers answered in the process sensorium
   (`state/answered!`), so a completion that follows is not suspected of
   ending blocked.
   An agent id whose agent has pending asks resolves its newest ask
   (`agent-ask-reply`) instead of nudging it; the answer always names the
   ask answered as :ask-id (nil when none was).
   With :deliver-to-successor? a reply that could not reach an ended ling
   is forwarded to its live successor of the same lineage
   (`successor-reply`). :by names who answers (`host-respond`)."
  ([opts]
   (let [r (reply! (assoc (host-reply-port) :respond! (host-respond (:by opts))) opts)]
     (when (:ok r)
       (doseq [id (distinct (remove nil? [(:to opts) (:ask-id r) (:successor r)]))]
         (state/answered! (sensorium) id)))
     r))
  ([{:keys [pending-ask? expired-ask known-ask agent-asks run-state respond! nudge!] :as port}
    {:keys [to message deliver-to-successor?] :as opts}]
   (let [run-state   (or run-state (constantly nil))
         expired-ask (or expired-ask (constantly nil))
         known-ask   (or known-ask (constantly nil))
         agent-asks  (or agent-asks (constantly nil))]
     (cond
       (str/blank? to)      {:ok false :error "reply needs `to` (an ask id or an agent id)"}
       (str/blank? message) {:ok false :error "reply needs `message`"}
       :else
       (let [r (case (reply-route pending-ask? expired-ask known-ask agent-asks run-state to)
                 :respond (assoc (respond! to message) :ask-id to)
                 :respond-agent (agent-ask-reply port to message (agent-asks to))
                 :expired (expired-ask-reply (assoc port :run-state run-state) to message
                                             (expired-ask to))
                 :gone    (gone-ask-reply to (known-ask to))
                 :coordinator (coordinator-reply port to message)
                 :refuse  (run-ended-refusal to (run-state to))
                 :nudge   (assoc (unknown-target-reply to (nudge! to message)) :ask-id nil))]
         (if deliver-to-successor?
           (successor-reply port opts r)
           r))))))

;; =============================================================================
;; Lifecycle
;; =============================================================================

(def retry-interval-ms
  "At most one re-attach attempt per this many ms, however often readers call."
  5000)

(defonce ^:private attached*
  ;; nil before start!, else {:sources [src] :sink f :last-try ms}
  (atom nil))

(defn retry-due?
  "May a re-attach be attempted at `now`, the last one having been at
   `last-try` (nil = never)? Pure."
  [last-try now interval]
  (or (nil? last-try) (>= (- now last-try) interval)))

(defn- missing
  "The sources of `started` that are not attached."
  [started]
  (vec (remove collect/source-attached? (:sources started))))

(defn- attach-each!
  [sink sources]
  (doseq [src sources]
    (try (collect/attach! src sink)
         (catch Throwable t
           (log/debug t "[sixth-sense] source attach threw" (collect/source-name src))))))

(defn ensure-attached!
  "Retry every started source that failed to attach (the host was not up
   yet, a registry was not loaded). Cheap and bounded: a no-op when all are
   attached or before `start!`, and at most one attempt per
   `retry-interval-ms` unless `force?`. Returns the ids still missing."
  ([] (ensure-attached! false))
  ([force?]
   (let [st @attached*]
     (when (and st (seq (missing st)))
       (let [now (System/currentTimeMillis)]
         (when (and (or force? (retry-due? (:last-try st) now retry-interval-ms))
                    (compare-and-set! attached* st (assoc st :last-try now)))
           (let [before (missing st)]
             (attach-each! (:sink st) before)
             (let [after (missing st)]
               (when (< (count after) (count before))
                 (log/info "[sixth-sense] late attach"
                           {:attached (mapv collect/source-name (remove (set after) before))}))
               (mapv collect/source-name after)))))))))

(defn sources-status
  "[{:id kw :attached bool}] of the started sources (empty before `start!`)."
  []
  (mapv (fn [src] {:id (collect/source-name src) :attached (collect/source-attached? src)})
        (:sources @attached*)))

(defn start!
  "Back the process sensorium with `store` (default: the configured snapshot
   file; nil = none) and attach every collect source to it (default: the
   collect sources plus the spawn-liveness watch, plus the git progress
   watch when config.edn [:services :agent :sixth-sense :git :enabled?] is
   true, plus the host pressure watch unless [... :host-pressure :enabled?]
   is false, plus the orphan JVM watch unless [... :orphan-jvm :enabled?]
   is false). A source that finds no host is remembered and retried by
   `ensure-attached!` (on every read, and on a later `start!`), and is
   logged at :warn once. Returns the source count."
  ([] (start! (-> (conj (collect/default-sources) (liveness/liveness-source))
                  (into (git-progress/configured-sources))
                  (into (host-pressure/configured-sources))
                  (into (worktree-collision/configured-sources))
                  (into (orphan-jvm/configured-sources)))
              (sstore/default-store)))
  ([sources] (start! sources nil))
  ([sources store]
   (if-let [st @attached*]
     (do (ensure-attached! true)
         (count (:sources st)))
     (let [s        (sensorium)
           restored (when store (state/attach-store! s store))
           ;; through the var, so a reloaded sense! takes effect at once
           sink     (fn [shout] (state/sense! s shout))
           srcs     (vec sources)]
       (attach-each! sink srcs)
       (if (compare-and-set! attached* nil {:sources srcs :sink sink
                                           :last-try (System/currentTimeMillis)})
         (let [miss (missing @attached*)]
           (log/info "[sixth-sense] started" {:sources (count srcs) :restored restored})
           (when (seq miss)
             (log/warn "[sixth-sense] sources not attached; will retry on read"
                       {:missing (mapv collect/source-name miss)}))
           (count srcs))
         ;; a concurrent start! won; its sources feed the same sensorium
         ;; (a channel id and a watch key are replaced, not doubled)
         (start! sources store))))))

(defn stop! []
  (when-let [{srcs :sources} @attached*]
    (doseq [s srcs]
      (try (collect/detach! s) (catch Throwable _ nil)))
    (reset! attached* nil))
  nil)

;; =============================================================================
;; Status (read-only)
;; =============================================================================

(defn status
  "What the process sensorium is listening with and how far everyone read,
   for `ss status`. Reads only; retries nothing.
   -> {:sources [{:id :attached}] :head n :epoch s :consumers {id n}
       :classes [kw] :aliases n :snapshot {:path s :attached bool}}"
  []
  (let [s    (sensorium)
        path (state/store-path s)]
    {:sources   (sources-status)
     :head      (state/head s)
     :epoch     (state/epoch s)
     :consumers (state/consumer-cursors s)
     :classes   (vec (classes/class-set (state/class-registry s)))
     :aliases   (count (classes/aliases))
     :snapshot  {:path (or path (sstore/default-path)) :attached (some? path)}}))

;; =============================================================================
;; Silencing a wrapped coordinator's own wakers (hive-tmux S2 auto-compact)
;; =============================================================================

(defn silence-wakers!
  "Silence the coordinator's OWN wakers before its pane is compacted, the fn
   hive-tmux S2 soft-resolves (hive-tmux.claude.ready/silence-sym) and calls
   with {:agent-ids [\"coordinator:<sid8>\" \"coordinator:<pid>\"] :session-id s}.
   Its `ss monitor` tails hold while muted, and its live awaiters are
   cancelled (kept, to be re-created). Only coordinator ids are acted on, and
   only awaiters owned by or addressed to one of them. Idempotent: an id
   already muted is reported :already and nothing moves. Everything comes
   back on `unsilence-wakers!`, on the session's next `ss monitor` (its
   reseed re-arms it from the hand-off), or after :ttl-ms (default
   silence/default-ttl-ms, at most silence/max-ttl-ms). See
   hive-agent.sixth-sense.silence.
   -> {:silenced [id] :already [id] :refused [id] :awaiters-cancelled [id]
       :until ms :ttl-ms n}"
  ([request] (silence-wakers! (silence/default-ports) request))
  ([ports request]
   (let [r (silence/silence! ports request)]
     (when (:until r)
       (silence/schedule-restore! ports (- (:until r) ((:now-ms ports)) -1)))
     r)))

(defn unsilence-wakers!
  "Lift the silence of `agent-ids` (and every expired one), re-creating the
   awaiters `silence-wakers!` cancelled.
   -> {:restored [id] :awaiters-restored [{:was id :now id | :error e}]}"
  ([agent-ids] (unsilence-wakers! (silence/default-ports) agent-ids))
  ([ports agent-ids] (silence/restore! ports agent-ids)))

(defn wakers-silenced?
  "Is any of `agent-ids` silenced now?"
  ([agent-ids] (wakers-silenced? (silence/default-ports) agent-ids))
  ([{:keys [mutes now-ms]} agent-ids]
   (silence/muted? ((:read mutes)) (vec agent-ids) (long (now-ms)))))

(m/=> silence-wakers! [:function
                       [:=> [:cat silence/SilenceRequest] silence/SilenceResult]
                       [:=> [:cat :map silence/SilenceRequest] silence/SilenceResult]])
(m/=> unsilence-wakers! [:function
                         [:=> [:cat [:maybe [:sequential :any]]] silence/RestoreResult]
                         [:=> [:cat :map [:maybe [:sequential :any]]] silence/RestoreResult]])
(m/=> wakers-silenced? [:function
                        [:=> [:cat [:sequential :any]] :boolean]
                        [:=> [:cat :map [:sequential :any]] :boolean]])
