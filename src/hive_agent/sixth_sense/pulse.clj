;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.pulse
  "The PULSE: who is alive and working, as one row per ling.

   A sense is something that needs the coordinator. Progress chatter is not
   one, so a coordinator whose lings are all mid-run drains an empty batch
   and cannot tell \"nothing needs you, four lings working\" from \"nothing
   is listening\". The pulse answers that without making progress a sense:
   every shout a ling makes (sense or not) updates that ling's BEAT, and a
   reader gets the beats beside its senses. A beat wakes nobody and consumes
   nothing.

   A pulse VALUE is {agent-id Beat}. A Beat is
     {:beat/agent s :beat/parent s? :beat/project s? :beat/state kw
      :beat/turn n? :beat/tools [s]? :beat/task s? :beat/at ms :beat/since ms}
   :beat/state is :working after a shout that is no sense, else the sense's
   class name as a keyword (:blocked, :ask, ...), so a ling that was blocked
   and shouts progress again reads :working. A kill's `aborting` note (a
   loop told to abort that has not exited yet) reads :aborting. A TERMINAL sense (completed,
   truncated, error, context-death) ENDS the run: the beat stays as an
   :ended marker that `view` hides, so the run's trailing chatter does not
   read as a ling at work.

   Bounded: beats idle longer than a ttl are forgotten on `live`, and at
   most `capacity` are kept, the longest idle dropped first.

   Stratum: Pure. The holder cell lives in hive-agent.sixth-sense.state."
  (:require [clojure.string :as str]
            [hive-agent.loop.task-label :as task-label]))

(def default-ttl-ms
  "A beat idle this long is forgotten: a ling that stopped without a
   terminal sense (a killed process, a restarted host)."
  1800000)

(def default-capacity 256)

(def empty-pulse {})

;; =============================================================================
;; Reading a shout
;; =============================================================================

(defn- field
  "The first present value under `ks` at the top of `shout`, then in its :data."
  [shout & ks]
  (let [data (when (map? (:data shout)) (:data shout))]
    (some (fn [k] (let [v (get shout k)] (if (some? v) v (get data k)))) ks)))

(defn- id-str [v]
  (cond (string? v)  (when-not (str/blank? v) v)
        (keyword? v) (name v)
        (some? v)    (str v)
        :else        nil))

(defn- text [shout]
  (let [m (or (:message shout) (get-in shout [:data :message]))]
    (when (string? m) m)))

(defn turn-of
  "The turn `shout` reports: its :turn, else the one its text names
   (\"bb-ling turn 35\"), else nil. Pure."
  [shout]
  (let [t (field shout :turn)]
    (cond (nat-int? t) (long t)
          (string? t)  (parse-long (str/trim t))
          :else        (some->> (text shout) (re-find #"\bturn (\d+)\b") second parse-long))))

(defn tools-of
  "The tools `shout` reports calling: its :tools, else the names its text
   lists (`tool_calls=[\"bash\"]`), else nil. Pure."
  [shout]
  (let [ts (field shout :tools)]
    (or (when (sequential? ts) (not-empty (vec (keep id-str ts))))
        (some->> (text shout)
                 (re-find #"tool_calls=\[([^\]]*)\]")
                 second
                 (re-seq #"\"([^\"]+)\"")
                 (mapv second)
                 not-empty))))

(defn- task-of
  "The LABEL of the task `shout` names (hive-agent.loop.task-label): one
   bounded line, whatever the emitter sent."
  [shout]
  (let [t (field shout :task)]
    (when (string? t) (not-empty (task-label/label t)))))

(defn- project-of
  "The project `shout` names, unless it is the host's \"global\" stamp."
  [shout]
  (let [p (id-str (field shout :project-id :project_id))]
    (when-not (= "global" p) p)))

;; =============================================================================
;; The fold
;; =============================================================================

(defn- trim-to
  "`pulse` cut to `capacity` beats: :ended markers go first (oldest first),
   then the longest idle live beats, so a burst of endings never evicts a
   ling at work."
  [pulse capacity]
  (if (<= (count pulse) capacity)
    pulse
    (into {} (take-last capacity
                        (sort-by (fn [[_ b]] [(if (= :ended (:beat/state b)) 0 1) (:beat/at b)])
                                 pulse)))))

(def revive-ms
  "After a terminal sense, shouts that are no sense do not bring the beat
   back for this long: a run's trailing chatter is not a new run."
  60000)

(defn- run-of
  "The run id `shout` names (its :run-id), else nil."
  [shout]
  (id-str (field shout :run-id :run_id)))

(defn- ended-run-chatter?
  "Is `shout`, heard at `now`, chatter of the run that ended beat `b`? It is
   when `b` ended less than `revive-ms` before, or, however late, when the
   shout names the very run that ended: a killed loop stuck in a provider
   call can shout its last turn and its `aborted/threw` line minutes after
   the kill, and a dead run's words never start a new one. A shout naming
   another run, or none, after the window is a new run."
  [b shout now]
  (and (= :ended (:beat/state b))
       (or (< (- now (:beat/at b)) revive-ms)
           (let [r (run-of shout)]
             (and (some? r) (= r (:beat/run b)))))))

(def ending-classes
  "Sense classes that end a beat without being a run's terminal sense: a
   ling that never started is not alive."
  #{:sense/never-started})

(defn- ends?
  "Does `shout`, perceived as `sense`, end its speaker's beat? A terminal
   sense, one of `ending-classes`, or an :aborted exit shout (a killed run,
   which no sense class perceives)."
  [sense shout]
  (boolean (or (:sense/terminal? sense)
               (contains? ending-classes (:sense/class sense))
               (contains? #{:aborted "aborted"} (or (:event-type shout) (:event_type shout))))))

(defn- start?
  "Does `shout` open a run (event-type started)?"
  [shout]
  (contains? #{:started "started"} (or (:event-type shout) (:event_type shout))))

(def host-classes
  "Sense classes the host speaks in a ling's name: what they tell happened to the
   ling or its work tree, and no run of it need be alive."
  #{:sense/commit :sense/worktree-collision :sense/duplicate-gate})

(defn- about?
  "Is `shout`, perceived as `sense`, news about its agent and not a word of it?
   A shout marked :status-neutral? is (an ask that timed out, the spawn queue),
   and one of `host-classes`."
  [sense shout]
  (or (contains? #{true "true"} (field shout :status-neutral? :status-neutral))
      (contains? host-classes (:sense/class sense))))

(defn- aborting?
  "Is `shout` a kill's note that its speaker's run was told to abort and has
   not exited yet (event-type aborting)?"
  [shout]
  (contains? #{:aborting "aborting"} (or (:event-type shout) (:event_type shout))))

(def wait-states
  "Event types of a pulse NOTE that name a non-sense beat state: a ling
   waiting on a heavy-run slot (hive-agent.loop.heavy-wait), or running in
   one, completes no turn and is not stuck."
  {:queued-on-slot :queued-on-slot "queued-on-slot" :queued-on-slot
   :heavy-running :heavy-running "heavy-running" :heavy-running
   :waiting-on-wave :waiting-on-wave "waiting-on-wave" :waiting-on-wave})

(defn- wait-state [shout]
  (get wait-states (or (:event-type shout) (:event_type shout))))

(defn- heard
  "What `shout` says about its speaker, as beat fields; absent facts omitted."
  [shout]
  (let [parent (id-str (field shout :parent-id :parent_id))
        proj   (project-of shout)
        turn   (turn-of shout)
        tools  (tools-of shout)
        task   (task-of shout)
        run    (run-of shout)]
    (cond-> {}
      run    (assoc :beat/run run)
      parent (assoc :beat/parent parent)
      proj   (assoc :beat/project proj)
      turn   (assoc :beat/turn turn)
      tools  (assoc :beat/tools tools)
      task   (assoc :beat/task task))))

(defn- end-of
  "What ended a beat: the class of `sense`, or :aborted when no sense did."
  [sense]
  (if sense (keyword (name (:sense/class sense))) :aborted))

(defn- told-of
  "`pulse` after news about `agent`, who says `identity`: no sign of life, so it
   makes no beat, revives none and refreshes none. A ling that waited on an ask
   waits no more: the news is that it was answered or timed out."
  [pulse agent identity sense]
  (if-let [{:beat/keys [state] :as old} (get pulse agent)]
    (assoc pulse agent (cond-> (merge old identity)
                         (and (= :ask state) (not (contains? host-classes (:sense/class sense))))
                         (assoc :beat/state :working)))
    pulse))

(defn- ended-beat
  "The :ended marker of a ling whose beat was `old`, after `shout` ended it. The
   run the shout names, else the one the beat was in, is the run whose later
   chatter stays ended (`ended-run-chatter?`)."
  [old shout sense now]
  (merge {:beat/end (end-of sense)} old
         (select-keys (heard shout) [:beat/parent :beat/project :beat/task :beat/run])
         {:beat/state :ended :beat/at now}))

(defn- live-beat
  "The beat of a ling, which was `old`, after it spoke `shout`. One that is
   revived after an end starts a new run: it keeps who it belongs to and what it
   was told to do, and forgets its progress."
  [old shout sense now]
  (merge {:beat/since now}
         (if (= :ended (:beat/state old))
           (select-keys old [:beat/parent :beat/project :beat/task])
           old)
         (heard shout)
         (when (start? shout) {:beat/started now})
         {:beat/at    now
          :beat/state (cond sense             (keyword (name (:sense/class sense)))
                            (aborting? shout) :aborting
                            :else             (or (wait-state shout) :working))}))

(defn beat
  "`pulse` after `agent` shouted `shout` at `now`, perceived as `sense` (nil
   when the shout is no sense). A sense that `ends?` (a terminal one, or one
   of `ending-classes`) ENDS the agent's beat, kept as an :ended marker
   `view` hides; its :beat/end names what ended it, :aborted for a kill, and
   the first end stands (killing a ling that had completed changes nothing).
   Any other shout `about?` its agent is no sign of life (`told-of`).
   A shout that is no sense within `revive-ms` of that end
   does not revive it (a run's trailing chatter is not a new run); a
   `started` shout, a sense, or any shout after the window does. Ended or
   not, a beat learns who and what a shout names (parent, project, task),
   so a next run is seen by its parent. A live beat is refreshed, keeping
   the parent, project, turn, tools and task it already knew when the
   shout names none; :beat/started is when it last heard a `started` shout.
   Bounded by `capacity` on every path. No agent, no change. Pure."
  ([pulse agent shout sense now] (beat pulse agent shout sense now default-capacity))
  ([pulse agent shout sense now capacity]
   (let [old      (get pulse agent)
         identity (select-keys (heard shout) [:beat/parent :beat/project :beat/task])]
     (cond
       (not (string? agent)) pulse

       (ends? sense shout)
       (trim-to (assoc pulse agent (assoc (ended-beat old shout sense now) :beat/agent agent)) capacity)

       (about? sense shout)
       (told-of pulse agent identity sense)

       (and (nil? sense) old (ended-run-chatter? old shout now) (not (start? shout)))
       (assoc pulse agent (merge old identity))

       :else
       (trim-to (assoc pulse agent (assoc (live-beat old shout sense now) :beat/agent agent)) capacity)))))

(defn live
  "`pulse` without the beats idle longer than `ttl-ms` at `now`. Pure."
  ([pulse now] (live pulse now default-ttl-ms))
  ([pulse now ttl-ms]
   (into {} (remove (fn [[_ b]] (> (- now (:beat/at b)) ttl-ms))) pulse)))

;; =============================================================================
;; Reading the pulse
;; =============================================================================

(defn admits?
  "Does `receptor` let beat `b` through? Its parent and projects apply as
   they do to a sense; its classes do not (a beat has no class). Pure."
  [receptor b]
  (let [{:receptor/keys [parent projects]} receptor]
    (and (or (str/blank? parent) (= parent (:beat/parent b)))
         (or (empty? projects) (contains? projects (:beat/project b))))))

(defn ->wire
  "Beat `b` as JSON at `now`: agent, state, idle-ms, and turn, tools,
   project, task when known. Pure."
  [b now]
  (cond-> {"agent"   (:beat/agent b)
           "state"   (name (:beat/state b))
           "idle-ms" (max 0 (- now (:beat/at b)))}
    (:beat/turn b)    (assoc "turn" (:beat/turn b))
    (:beat/tools b)   (assoc "tools" (:beat/tools b))
    (:beat/project b) (assoc "project" (:beat/project b))
    (:beat/task b)    (assoc "task" (:beat/task b))))

(defn view
  "The beats of `pulse` that `receptor` admits, that are `live` at `now` and
   that have not ended, as wire rows ordered by agent. Pure."
  ([pulse receptor now] (view pulse receptor now default-ttl-ms))
  ([pulse receptor now ttl-ms]
   (->> (vals (live pulse now ttl-ms))
        (remove #(= :ended (:beat/state %)))
        (filter #(admits? receptor %))
        (sort-by :beat/agent)
        (mapv #(->wire % now)))))
