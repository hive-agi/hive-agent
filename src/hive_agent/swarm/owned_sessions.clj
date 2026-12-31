;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.owned-sessions
  "Ledger of the long-lived sessions a ling started through hive tools (today:
   CIDER/nREPL sessions spawned with a delegated `code cider spawn`), owned by
   the ling's agent id.

   Identity. A name is not an identity: names are reused, and ports are
   recycled. Each recorded spawn gets a fresh id, and for a JVM REPL type the
   bridge adds `-J-Dhive.owned-session=<id>` to its extra_args. That marker
   rides the argv of the launched process (the clojure script and the JVM it
   execs, one pid), survives Emacs' port-in-use respawn (which reuses the
   extra args), and no other process carries it. A reap signals only a
   process bearing the marker, at its exact pid and start instant, and asks
   Emacs only when Emacs' own entry names the same owner on that process's
   port. A row with no marker (cljs, cljw, cljrs) cannot be proven and is
   never touched; the reap reports it.

   Only the ling tool bridge records here. A coordinator or a human spawns
   through the MCP transport, never through the bridge, and an owner id that
   names a coordinator or a human is refused anyway.

   Rows are keyed by id. Pure decisions plus one atom; a persistence hook
   (set by the effect layer's install!) sees every change. The effects live
   in hive-agent.swarm.owned-sessions-effect."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(def tag-property "hive.owned-session")

(defn- arg [args k]
  (or (get args k) (get args (name k))))

(defn- command-words
  "The words of a consolidated `command`, e.g. \"cider spawn\" -> [\"cider\" \"spawn\"]."
  [args]
  (let [c (arg args :command)]
    (when (or (string? c) (keyword? c))
      (str/split (str/trim (name c)) #"\s+"))))

(defn spawn-call?
  "True when TOOL-NAME with ARGS asks for a new CIDER session. Pure."
  [tool-name args]
  (and (= "code" (str tool-name))
       (= ["cider" "spawn"] (command-words args))))

(defn- session-name
  "The session a call names: session_name, else name. Pure."
  [args]
  (or (not-empty (str (or (arg args :session_name) "")))
      (not-empty (str (or (arg args :name) "")))))

(defn session-call
  "{:verb :session} when TOOL-NAME with ARGS addresses a named CIDER session,
   else nil. Pure."
  [tool-name args]
  (let [[sub verb] (command-words args)
        nm (session-name args)]
    (when (and (= "code" (str tool-name)) (= "cider" sub) verb nm (not= "spawn" verb))
      {:verb verb :session nm})))

(def ^:private not-a-ling
  "Owner ids that are never a ling: their sessions are never recorded."
  #"(?i)^(coordinator|human|operator|pedro)([:-].*)?$")

(defn ling-owner?
  "True when AGENT-ID can own a reapable session: a non-blank id naming
   neither a coordinator nor a human. Pure."
  [agent-id]
  (let [s (some-> agent-id str str/trim)]
    (boolean (and (seq s) (not (re-matches not-a-ling s))))))

;; ── identity marker ─────────────────────────────────────────────────────

(defn new-id [] (str (java.util.UUID/randomUUID)))

(defn marker-args
  "The argv forms the marker of ID takes: the clojure CLI's -J opt and the
   JVM's -D property. Pure."
  [id]
  #{(str "-J-D" tag-property "=" id) (str "-D" tag-property "=" id)})

(defn markable?
  "True when a spawn of ARGS launches through the clojure CLI, where an extra
   -J opt reaches the JVM's argv. Pure."
  [args]
  (contains? #{"clj" "cljel"} (or (some-> (arg args :repl_type) name) "clj")))

(defn- extra-args-vec
  "A spawn's extra_args as a vector of strings, in the shapes hive-emacs
   accepts: nil, a sequential, a JSON array's text, or one lone string. Pure."
  [v]
  (cond
    (nil? v) []
    (sequential? v) (mapv str v)
    (and (string? v) (str/starts-with? (str/trim v) "["))
    (try (let [d (json/read-str v)] (if (sequential? d) (mapv str d) [v]))
         (catch Exception _ [v]))
    (str/blank? (str v)) []
    :else [(str v)]))

(defn mark-spawn-args
  "ARGS with ID's marker appended to extra_args, when the spawn is markable.
   Pure."
  [args id]
  (if-not (markable? args)
    args
    (-> (dissoc args "extra_args")
        (assoc :extra_args (conj (extra-args-vec (arg args :extra_args))
                                 (str "-J-D" tag-property "=" id))))))

(defn- answer-map
  "The spawn's answer text -> map, or nil. hive-emacs may append prompt text
   after the JSON, so the first JSON object in the text is read."
  [answer]
  (cond
    (map? answer) answer
    (string? answer)
    (let [s (str/trim answer)]
      (or (try (let [m (json/read-str s :key-fn keyword)] (when (map? m) m))
               (catch Exception _ nil))
          (when-let [i (str/index-of s "{")]
            (try (let [m (json/read (java.io.PushbackReader. (java.io.StringReader. (subs s i)))
                                    :key-fn keyword)]
                   (when (map? m) m))
                 (catch Exception _ nil)))))
    :else nil))

(defn- port-of [v]
  (cond (integer? v) (long v)
        (string? v) (parse-long v)
        :else nil))

(defn spawn-row
  "The ledger row for a spawn OWNER asked for with ARGS (as sent, marker
   included) that answered ANSWER, at NOW-MS, under ID. nil when OWNER is not
   a ling or the spawn names no session. The session is named by name or
   session_name. :marked? says whether ID's marker went into its argv. Pure."
  [owner args answer now-ms id]
  (let [nm (session-name args)
        a  (answer-map answer)]
    (when (and nm id (ling-owner? owner))
      {:id          id
       :session     nm
       :kind        :cider
       :owner       (str owner)
       :spawner     (str owner)
       :marked?     (boolean (some (marker-args id) (extra-args-vec (arg args :extra_args))))
       :port        (or (port-of (:port a)) (port-of (arg args :port)))
       :project-dir (or (:project-dir a) (arg args :project_dir) (arg args :directory))
       :started-ms  now-ms
       :users       #{}
       :status      :live})))

(defn answer-text
  "The text of an executor answer {:success :result}: the MCP content text,
   a :text, or the result itself when it is a string. Pure."
  [result]
  (let [r (:result result)]
    (cond
      (string? r) r
      (string? (:text r)) (:text r)
      (string? (get-in r [:content 0 :text])) (get-in r [:content 0 :text])
      :else nil)))

(defn ok-answer?
  "True when an executor answer succeeded and its MCP payload is no error. Pure."
  [result]
  (boolean (and (:success result)
                (not (get-in result [:result :isError])))))

(def reapable-statuses
  "Statuses a reap of the owner acts on. :reaping is a row a finished run
   has claimed and the background reap has not settled yet."
  #{:live :reaping})

(defn reap-plan
  "What AGENT-ID's end does to LEDGER: {:stop [row ...] :hand-off [[row heir] ...]}.
   Only rows AGENT-ID owns in a reapable status are considered. A row another
   agent still uses (one of its :users for which LIVE? is true) is handed to
   that agent instead of stopped. Pure."
  [ledger agent-id live?]
  (reduce (fn [acc row]
            (if-let [heir (->> (:users row) (remove #{agent-id}) sort (filter live?) first)]
              (update acc :hand-off conj [row heir])
              (update acc :stop conj row)))
          {:stop [] :hand-off []}
          (->> (vals ledger)
               (filter #(and (= agent-id (:owner %)) (reapable-statuses (:status %))))
               (sort-by (juxt :session :id)))))

;; ── persistence codec (pure) ────────────────────────────────────────────

(def ^:private persisted-keys
  [:id :session :kind :owner :spawner :marked? :port :project-dir :started-ms :users :status :reason
   :pid :proc-start :host])

(defn ->edn
  "LEDGER as EDN text, rows only with their plain keys. Pure."
  [ledger]
  (pr-str (into (sorted-map) (map (fn [[k v]] [k (select-keys v persisted-keys)])) ledger)))

(defn <-edn
  "EDN text -> ledger map, rows without a matching :id dropped; nil on
   unreadable text. A restored row of a run that was mid-reap is :live
   again, so the boot sweep takes it. Pure."
  [text]
  (try
    (let [m (edn/read-string text)]
      (when (map? m)
        (into {}
              (keep (fn [[k v]]
                      (when (and (string? k) (map? v) (= k (:id v)))
                        [k (cond-> (update v :users #(set (or % #{})))
                             (= :reaping (:status v)) (assoc :status :live))])))
              m)))
    (catch Exception _ nil)))

;; ── shell: the one atom ─────────────────────────────────────────────────

(defonce ^:private ledger* (atom {}))

(defonce ^:private on-change*
  ;; (fn [ledger]) called after every change; the effect layer's install!
  ;; sets it to persist the ledger. nil in tests and off-host.
  (atom nil))

(defn set-on-change!
  "Install F (fn [ledger]) as the change hook, or nil to remove it."
  [f]
  (reset! on-change* f))

(defn- change!
  [f & args]
  (let [after (apply swap! ledger* f args)]
    (when-let [hook @on-change*]
      (try (hook after) (catch Throwable _ nil)))
    after))

(defn ledger
  "Every recorded session, by id."
  []
  @ledger*)

(defn row [id] (get @ledger* id))

(defn rows-named
  "Rows recorded under session name NM, oldest first."
  [nm]
  (->> (vals @ledger*) (filter #(= nm (:session %))) (sort-by :started-ms) vec))

(defn restore!
  "Merge restored ROWS (from <-edn) under the ones already present."
  [rows]
  (change! #(merge rows %))
  nil)

(defn record!
  "Record ROW (from spawn-row); nil rows are ignored. Returns ROW."
  [row]
  (when row (change! assoc (:id row) row))
  row)

(defn note-use!
  "AGENT-ID used session NM: noted on the newest reapable row of that name."
  [nm agent-id]
  (when (and nm agent-id)
    (when-let [r (last (filter #(reapable-statuses (:status %)) (rows-named nm)))]
      (change! (fn [m] (if (contains? m (:id r))
                         (update-in m [(:id r) :users] (fnil conj #{}) (str agent-id))
                         m)))))
  nil)

(defn forget! [id] (change! dissoc id) nil)

(defn- update-row! [id f & args]
  (change! (fn [m] (if (contains? m id) (apply update m id f args) m)))
  nil)

(defn hand-off! [id new-owner] (update-row! id assoc :owner new-owner :status :live))

(defn mark! [id status reason] (update-row! id assoc :status status :reason reason))

(defn pin!
  "Record on row ID the (PID, PROC-START) of the process carrying its marker."
  [id pid proc-start]
  (update-row! id assoc :pid pid :proc-start proc-start))

(defn claim-for-reap!
  "Mark every row OWNER? accepts whose status is in STATUSES (default
   #{:live}) :reaping, atomically. The claimed ids. A reap acts only on the
   ids it claimed, so a session the same agent id records afterwards (a
   respawned ling under a reused name) is never in an earlier run's reap."
  ([agent-id] (claim-for-reap! #(= agent-id %) #{:live}))
  ([owner? statuses]
   (let [ids (atom [])]
     (change! (fn [m]
                (reset! ids [])
                (reduce-kv (fn [acc id r]
                             (if (and (owner? (:owner r)) (statuses (:status r)))
                               (do (swap! ids conj id) (assoc acc id (assoc r :status :reaping)))
                               acc))
                           m m)))
     @ids)))

(defn live-owned-by
  "Rows AGENT-ID owns whose status is still :live."
  [agent-id]
  (->> (vals @ledger*)
       (filter #(and (= agent-id (:owner %)) (= :live (:status %))))
       (sort-by (juxt :session :id))
       vec))

(defn observe-call!
  "Bookkeeping after a delegated call AGENT-ID made (OK? = it succeeded). A
   spawn is recorded under ID, ARGS being the args as sent (marker included);
   any other verb on a recorded session notes the use. A kill-session
   forgets nothing: a row is identified by its process, not its name, and
   the owner's reap proves it gone. Never throws. Returns nil."
  [agent-id tool-name args ok? answer started-ms id]
  (try
    (cond
      (not ok?) nil
      (spawn-call? tool-name args)
      (record! (spawn-row agent-id args answer (or started-ms (System/currentTimeMillis)) id))
      :else
      (when-let [{:keys [verb session]} (session-call tool-name args)]
        (when-not (#{"kill-session" "kill-all"} verb)
          (note-use! session agent-id))))
    (catch Throwable _ nil))
  nil)

(defn reset-all!
  "Forget every row and drop the change hook. Tests only."
  []
  (reset! on-change* nil)
  (reset! ledger* {}))
