;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.detail
  "Sense DETAIL: the few facts of a shout a coordinator needs to act on a
   sense without a second lookup (why a ling stopped, which run, which
   task), projected through a WHITELIST registry.

   A detail FIELD is one registration {:detail/key k :wire \"k\" :read f}:
   `f` reads the value from a shout (usually its :data), and the value is
   kept only when it is a scalar (string, keyword, number, boolean). Nothing
   outside the registry ever reaches a sense, so a ling's :data can grow
   without widening the wire contract. Adding a field is `register-field!`,
   never an edit to `project`.

   Two strata, as in hive-agent.sixth-sense.classes:
     - pure: a field table is a vector of specs; `project` and `->wire` are
       functions of it.
     - the process-wide table: one atom, touched by `register-field!` and
       `unregister-field!`, read by `fields`."
  (:require [clojure.string :as str]
            [hive-agent.loop.task-label :as task-label]))

;; =============================================================================
;; Pure readers
;; =============================================================================

(defn- scalar
  "`v` when it can ride the wire as one JSON scalar, else nil."
  [v]
  (cond
    (and (string? v) (not (str/blank? v))) v
    (or (keyword? v) (number? v) (boolean? v)) v
    :else nil))

(defn- id-string
  "An identifier as a string (ids arrive as strings, keywords or uuids)."
  [v]
  (cond
    (keyword? v) (subs (str v) 1)
    (or (string? v) (uuid? v) (number? v)) (let [s (str v)] (when-not (str/blank? s) s))
    :else nil))

(defn- keywordish
  "A keyword from a keyword or its JSON string spelling."
  [v]
  (cond
    (keyword? v) v
    (and (string? v) (not (str/blank? v))) (keyword (str/replace (str/trim v) #"^:" ""))
    :else nil))

(defn data-at
  "A reader of the first present value under `ks` in the shout's :data, then
   at the top of the shout. Keys are tried as given, so pass the kebab and
   snake spellings a JSON hop may produce."
  [& ks]
  (fn [shout]
    (let [data (when (map? (:data shout)) (:data shout))]
      (some (fn [k] (let [v (or (get data k) (get shout k))] (when (some? v) v))) ks))))

(defn truncate
  "`s` cut to at most `n` characters."
  [n s]
  (when (string? s) (if (> (count s) n) (subs s 0 n) s)))

(def evidence-keys
  "The delivery facts an :evidence detail keeps (hive-agent.loop.delivery-evidence)."
  [:dir :branch :base :commits-ahead :dirty?])

(defn scalar-record
  "`m` (a map, keys keywords or their JSON strings) cut to `ks` whose
   values are scalars, or nil when none is. A record field's :keep.
   A false value is kept (a clean tree is :dirty? false). Multiple evidence
   trees retain their per-directory records."
  [ks m]
  (if (sequential? m)
    (let [records (vec (keep #(scalar-record ks %) m))]
      (when (seq records) records))
    (when (map? m)
      (let [r (into {}
                    (keep (fn [k] (let [v (get m k (get m (name k)))]
                                    (when-some [v (scalar v)] [k v]))))
                    ks)]
        (when (seq r) r)))))

(def task-max-chars 200)

(def probe-max-chars
  "Longest stall-probe summary a :blocked sense keeps
   (hive-agent.loop.stall-probe/summary)."
  600)

(def commit-keys
  "The facts a :commit detail keeps (hive-agent.sixth-sense.git-progress)."
  [:repo :branch :head :prev-head :path])

(def host-pressure-keys
  "The facts a :host-pressure detail keeps (hive-agent.sixth-sense.host-pressure)."
  [:state :prev-state :mem-available-gb :swap-used-pct :load-per-core :cores])

(def orphan-jvm-keys
  "The facts an :orphan-jvm detail keeps (hive-agent.sixth-sense.orphan-jvm)."
  [:pid :rss-mb :cwd :worktree :owner-guess :kind :port])

(def collision-keys
  "The facts a :worktree-collision detail keeps (hive-agent.sixth-sense.worktree-collision)."
  [:path :repo :branch :owners])

(def duplicate-gate-keys
  "The facts a :duplicate-gate detail keeps (hive-git.gate.sense)."
  [:head :sha :why :running :asked])

;; =============================================================================
;; The field table (data)
;; =============================================================================

(def builtin-fields
  "The detail fields sixth-sense ships with, in wire order. A field's
   optional :keep projects the read value (default: one scalar). :task is
   the task's LABEL (hive-agent.loop.task-label), so a shout that carries a
   whole brief still yields the line naming the work, not its preamble.
   :cwd, :restored-at and :last-event-at are carried by host-restart senses
   (hive-agent.sixth-sense.restart)."
  [{:detail/key :termination    :wire "termination"
    :read (comp keywordish (data-at :termination))}
   {:detail/key :error/type     :wire "error-type"
    :read (comp keywordish (data-at :error/type :error-type :error_type))}
   {:detail/key :reason         :wire "reason"
    :read (comp keywordish (data-at :reason))}
   {:detail/key :suspect        :wire "suspect"
    :read (comp keywordish (data-at :suspect))}
   {:detail/key :evidence       :wire "evidence"
    :read (data-at :evidence)
    :keep (partial scalar-record evidence-keys)}
   {:detail/key :task-id        :wire "task-id"
    :read (comp id-string (data-at :task-id :task_id))}
   {:detail/key :run-id         :wire "run-id"
    :read (comp id-string (data-at :run-id :run_id))}
   {:detail/key :awaiter-id     :wire "awaiter-id"
    :read (comp id-string (data-at :awaiter-id :awaiter_id))}
   {:detail/key :ask-id         :wire "ask-id"
    :read (comp id-string (data-at :ask-id :ask_id))}
   ;; Only an ask that is a plea carries one: its asker works on meanwhile.
   {:detail/key :plea-id        :wire "plea-id"
    :read (comp id-string (data-at :plea-id :plea_id))}
   {:detail/key :idle-ms        :wire "idle-ms"
    :read (comp #(when (number? %) (long %)) (data-at :idle-ms :idle_ms))}
   {:detail/key :phase          :wire "phase"
    :read (comp keywordish (data-at :phase))}
   {:detail/key :phase-tools    :wire "phase-tools"
    :read (fn [shout]
            (let [d (:data shout)
                  ts (when (map? d) (:tools d))]
              (when (and (sequential? ts) (seq ts) (some? (:phase d)))
                (truncate task-max-chars (str/join "," (map str ts))))))}
   {:detail/key :probe          :wire "probe"
    :read (comp #(truncate probe-max-chars %) (data-at :probe-summary :probe_summary))}
   {:detail/key :probe-error    :wire "probe-error"
    :read (comp #(truncate task-max-chars %) (data-at :probe-error :probe_error))}
   {:detail/key :kanban-task-id :wire "kanban-task-id"
    :read (comp id-string (data-at :kanban-task-id :kanban_task_id))}
   {:detail/key :task           :wire "task"
    :read (fn [shout]
            (when (string? (:task shout))
              (truncate task-max-chars (task-label/subject-line (:task shout)))))}
   {:detail/key :commit         :wire "commit"
    :read (data-at :commit)
    :keep (partial scalar-record commit-keys)}
   {:detail/key :host-pressure  :wire "host-pressure"
    :read (data-at :host-pressure)
    :keep (partial scalar-record host-pressure-keys)}
   {:detail/key :orphan-jvm     :wire "orphan-jvm"
    :read (data-at :orphan-jvm)
    :keep (partial scalar-record orphan-jvm-keys)}
   {:detail/key :worktree-collision :wire "worktree-collision"
    :read (data-at :worktree-collision)
    :keep (partial scalar-record collision-keys)}
   {:detail/key :duplicate-gate :wire "duplicate-gate"
    :read (fn [shout] (let [d (:data shout)]
                        (when (and (map? d) (:sha d) (:head d))
                          {:head (:head d) :sha (:sha d) :why (:why d)
                           :running (get-in d [:running :caller])
                           :asked (get-in d [:asked :caller])})))
    :keep (partial scalar-record duplicate-gate-keys)}
   {:detail/key :cwd            :wire "cwd"
    :read (fn [shout] (let [d (:data shout)] (when (map? d) (:cwd d))))}
   {:detail/key :restored-at    :wire "restored-at"
    :read (comp #(when (number? %) (long %)) (data-at :restored-at :restored_at))}
   {:detail/key :last-event-at  :wire "last-event-at"
    :read (comp #(when (number? %) (long %)) (data-at :last-event-at :last_event_at))}])

(defn- valid-field?
  [{:keys [read wire] k :detail/key}]
  (and (keyword? k) (string? wire) (not (str/blank? wire)) (fn? read)))

(defn with-field
  "Field table with `spec` added (replacing a field of the same key).
   Throws on an invalid spec."
  [fields spec]
  (when-not (valid-field? spec)
    (throw (ex-info "invalid sense detail field" {:spec (dissoc spec :read)})))
  (conj (filterv #(not= (:detail/key spec) (:detail/key %)) fields) spec))

(defn without-field [fields k] (filterv #(not= k (:detail/key %)) fields))

;; =============================================================================
;; Pure projections
;; =============================================================================

(defn project
  "The detail map of `shout` under `fields`: {detail-key value}, only the
   fields that read a value. A field keeps its value through its :keep
   projector, default `scalar` (one JSON scalar); a record field (e.g.
   :evidence) keeps a flat map of scalars. Empty when none do. Pure."
  [fields shout]
  (into {}
        (keep (fn [{k :detail/key read :read keep-fn :keep}]
                (when-let [v ((or keep-fn scalar) (try (read shout) (catch Throwable _ nil)))]
                  [k v])))
        fields))

(defn- wire-value
  "A detail value as JSON: a keyword as its name, a set (e.g. the lifecycle
   :exits a completion absorbed) as a sorted vector of such values, a record
   (e.g. :evidence) as a map of such values keyed by name."
  [v]
  (cond (keyword? v) (subs (str v) 1)
        (set? v)     (vec (sort (map #(if (keyword? %) (subs (str %) 1) (str %)) v)))
        (sequential? v) (mapv wire-value v)
        (map? v)     (into {} (map (fn [[k x]] [(if (keyword? k) (name k) (str k)) (wire-value x)])) v)
        :else        v))

(defn ->wire
  "A detail map as JSON: each key by its field's :wire name, keyword values
   as their names. Keys no field declares keep their plain name. Pure."
  [fields detail]
  (let [wire-of (into {} (map (juxt :detail/key :wire)) fields)]
    (into {}
          (map (fn [[k v]] [(or (wire-of k) (subs (str k) 1)) (wire-value v)]))
          detail)))

;; =============================================================================
;; Process-wide field table
;; =============================================================================

(defonce ^:private fields* (atom builtin-fields))

(defn fields "The live field table." [] @fields*)

(defn register-field!
  "Whitelist a further detail field process-wide. Returns its key."
  [spec]
  (swap! fields* with-field spec)
  (:detail/key spec))

(defn unregister-field! [k] (swap! fields* without-field k) k)

(defn reset-fields!
  "Back to the built-in fields (tests, REPL)."
  []
  (reset! fields* builtin-fields))
