;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.ss-monitor
  "`bb ss-monitor`: the command `ss monitor` answers. It tails the sixth-sense
   snapshot (~/.local/share/hive-agent/sixth-sense.edn) READ-ONLY and prints
   one line per new matching sense. It runs in babashka, so it starts no JVM.
   The `clojure -M -m hive-agent.sixth-sense.watch` it replaces took about
   0.5-1 GB per watcher.

   It is a port of ~/.local/bin/hive-sense-watch, with two differences:
     - The snapshot is read as EDN, so the order of keys in an entry does not
       matter. The perl and python tails matched with regexes, and a
       :sense/project-first entry broke them.
     - No replay. The first READABLE snapshot only seeds the cursor at its
       head. While the snapshot is unreadable (absent, torn, not a log) the
       watcher stays unseeded and prints nothing, so a watcher started
       during an outage does not dump the retained log once the file comes
       back. --from-start prints the retained log on purpose.

   Uses only clojure.* and the JDK. hive-agent.sixth-sense.core needs malli,
   so this namespace does not load it. Instead it restates core/admits? and
   lineage/closure (same semantics; the JVM watch_test checks that the flags
   round-trip).

   Stratified:
     pure      `parse-args`, `read-snapshot`, `admits?`, `closure`, `step`,
               `format-line`
     boundary  `tail!` over injected ports; `file-loader`; `-main`.

   Flags: --path FILE, --parent ID ('*' or 'all': any parent), --agents a,b
   (these agents and every ling under them), --projects a,b, --classes a,b,
   --text SUBSTRING (case-insensitive, on the sense text), --interval-ms N,
   --max-misses N, --from-start. Exits 2 on bad flags. Exits 1, with the
   reason on stderr, after --max-misses unreadable polls in a row."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.time Instant)))

(def default-interval-ms 1000)

(def default-max-misses
  "Consecutive unreadable polls after which the watcher gives up (exit 1)."
  60)

(def max-text-chars
  "A sense's text is cut to this many characters on its line."
  300)

(def opt-in-classes
  "Classes a receptor hears only when it names them (core/opt-in-classes)."
  #{:sense/commit :sense/host-pressure :sense/orphan-jvm})

(def any-parent
  "--parent values that lift the parent filter."
  #{"*" "all"})

(def max-depth
  "Bound on the lineage walk (lineage/default-max-depth)."
  32)

;; =============================================================================
;; Pure: argv -> options
;; =============================================================================

(defn wire->class
  "\"ask\" | \"sense/ask\" | \":sense/ask\" -> :sense/ask; blank -> nil. Pure."
  [x]
  (let [s (str/trim (str x))
        s (if (str/starts-with? s ":") (subs s 1) s)]
    (when-not (str/blank? s)
      (if (str/includes? s "/") (keyword s) (keyword "sense" s)))))

(defn- split-list
  [s]
  (->> (str/split (str s) #",") (map str/trim) (remove str/blank?) vec))

(def ^:private known-flags
  #{"--path" "--parent" "--agents" "--projects" "--classes" "--text"
    "--interval-ms" "--max-misses" "--from-start"})

(defn- parse-flags
  "argv -> [{flag value} nil] or [nil error]. --from-start is bare. Pure."
  [argv]
  (loop [args (vec argv) acc {}]
    (if-let [flag (first args)]
      (if (= "--from-start" flag)
        (recur (subvec args 1) (assoc acc flag true))
        (let [value (second args)]
          (if (or (nil? value) (str/starts-with? (str value) "--"))
            [nil (str flag " needs a value")]
            (recur (subvec args 2) (assoc acc flag value)))))
      [acc nil])))

(defn- parse-long*
  [s]
  (when s (try (Long/parseLong (str/trim s)) (catch Exception _ -1))))

(defn parse-args
  "argv -> {:path s? :receptor r :from-start? b :interval-ms n :max-misses n}
   or {:error msg}. The receptor is {:parent s? :agents #{} :projects #{}
   :classes #{kw} :text s?}: an absent or empty key admits everything. Pure."
  [argv]
  (let [[flags error] (parse-flags argv)
        unknown  (when flags (first (remove known-flags (keys flags))))
        interval (parse-long* (get flags "--interval-ms"))
        misses   (parse-long* (get flags "--max-misses"))
        parent   (some-> (get flags "--parent") str/trim not-empty)
        text     (some-> (get flags "--text") str/trim not-empty)]
    (cond
      error   {:error error}
      unknown {:error (str "unknown flag " unknown)}
      (and interval (not (pos? interval))) {:error "--interval-ms needs a positive integer"}
      (and misses (not (pos? misses)))     {:error "--max-misses needs a positive integer"}
      :else
      (cond-> {:from-start? (boolean (get flags "--from-start"))
               :interval-ms (or interval default-interval-ms)
               :max-misses  (or misses default-max-misses)
               :receptor    (cond-> {:agents   (set (split-list (get flags "--agents")))
                                     :projects (set (split-list (get flags "--projects")))
                                     :classes  (set (keep wire->class (split-list (get flags "--classes"))))}
                              (and parent (not (any-parent parent))) (assoc :parent parent)
                              text (assoc :text text))}
        (get flags "--path") (assoc :path (get flags "--path"))))))

;; =============================================================================
;; Pure: snapshot text -> log
;; =============================================================================

(defn- entry
  [e]
  (when (and (vector? e) (= 2 (count e)) (integer? (first e)) (map? (second e)))
    [(long (first e)) (second e)]))

(defn read-snapshot
  "Snapshot TEXT -> {:epoch e :head n :entries [[seq sense] ...]}, or nil when
   it is not a readable sense log (blank, torn, wrong shape). Entries are
   read as EDN, so the order of keys in a sense does not matter. An unknown
   tagged literal does not fail the read. :head is (dec :next), else the
   highest seq retained. Pure."
  [text]
  (when-not (str/blank? text)
    (let [v   (try (edn/read-string {:default tagged-literal} text) (catch Exception _ ::bad))
          log (when (map? v) (:log v))]
      (when (and (map? log) (vector? (:entries log)))
        (let [entries (into [] (keep entry) (:entries log))
              nxt     (:next log)]
          {:epoch   (:epoch log)
           :head    (if (and (integer? nxt) (pos? nxt))
                      (dec (long nxt))
                      (reduce max 0 (map first entries)))
           :entries entries})))))

;; =============================================================================
;; Pure: receptor
;; =============================================================================

(defn- id-str
  [v]
  (cond (string? v)  (not-empty (str/trim v))
        (keyword? v) (name v)
        (some? v)    (str v)
        :else        nil))

(defn sense-parents
  "{agent parent} as `senses` record it; later senses win. Pure."
  [senses]
  (into {} (keep (fn [s]
                   (let [a (id-str (:sense/agent s)) p (id-str (:sense/parent s))]
                     (when (and a p (not= a p)) [a p]))))
        senses))

(defn closure
  "`agents` and every descendant under `parents` ({child parent}), at most
   `max-depth` levels down. Cycle-safe. Pure."
  [agents parents]
  (let [kids (reduce-kv (fn [m c p] (update m p (fnil conj #{}) c)) {} parents)]
    (loop [seen (set (keep id-str agents)) frontier seen depth 0]
      (if (or (empty? frontier) (>= depth max-depth))
        seen
        (let [found (into #{} (comp (mapcat #(get kids %)) (remove seen)) frontier)]
          (recur (into seen found) found (inc depth)))))))

(defn admits?
  "Does `receptor` let `sense` through? This is core/admits? plus :text:
   parent equal, agent or parent within :agents, project within :projects,
   class within :classes (none named: every class but `opt-in-classes`), and
   :text a case-insensitive substring of the sense text. Pure."
  [{:keys [parent agents projects classes text]} sense]
  (let [cls (:sense/class sense)]
    (and (or (str/blank? parent) (= parent (:sense/parent sense)))
         (or (empty? agents)
             (contains? agents (id-str (:sense/agent sense)))
             (contains? agents (id-str (:sense/parent sense))))
         (or (empty? projects) (contains? projects (:sense/project sense)))
         (if (empty? classes) (not (contains? opt-in-classes cls)) (contains? classes cls))
         (or (str/blank? text)
             (str/includes? (str/lower-case (str (:sense/text sense))) (str/lower-case text))))))

;; =============================================================================
;; Pure: one line per sense, the tail step
;; =============================================================================

(defn- one-line
  [s]
  (let [flat (->> (str/split (str s) #"\s+") (remove str/blank?) (str/join " "))]
    (if (> (count flat) max-text-chars) (str (subs flat 0 max-text-chars) "...") flat)))

(defn format-line
  "A sense as one line: `<iso-instant> <class> <agent> [<project>] <text>`,
   the format of hive-agent.sixth-sense.watch/format-line. Never contains a
   newline. Pure."
  [{:sense/keys [at class agent project text]}]
  (str/join " " (cond-> [(str (Instant/ofEpochMilli (long (if (number? at) at 0))))
                         (if (keyword? class) (name class) (str (or class "unknown")))
                         (or (id-str agent) "unknown")]
                  (not (str/blank? (str project))) (conj (str "[" project "]"))
                  true (conj (one-line text)))))

(defn initial-state
  "An UNSEEDED watcher: no cursor until the first readable snapshot. Pure."
  [from-start?]
  {:epoch nil :cursor nil :from-start? (boolean from-start?)})

(defn step
  "One poll: `snap` (`read-snapshot` output, or nil when unreadable) x `state`
   x `receptor` -> {:state state' :lines [line ...]}.
     - nil snap: nothing changes, so an unseeded watcher stays unseeded.
     - first readable snap: the cursor is seeded at its head and nothing is
       printed (--from-start: everything retained is printed).
     - another epoch, or a cursor beyond the head (the log was reset): the
       new log is read from its start.
   :agents is closed under the parent chain the retained senses record, so
   a grandchild spawned while watching is heard. Pure."
  [snap {:keys [epoch cursor from-start?] :as state} receptor]
  (if (nil? snap)
    {:state state :lines []}
    (let [{:keys [head entries]} snap
          reset? (and (some? cursor) (some? epoch) (not= epoch (:epoch snap)))
          cur    (cond reset?          0
                       (nil? cursor)   (if from-start? 0 head)
                       (> cursor head) 0
                       :else           cursor)
          r      (cond-> receptor
                   (seq (:agents receptor))
                   (update :agents closure (sense-parents (map second entries))))
          fresh  (->> entries
                      (filter #(> (first %) cur))
                      (map second)
                      (filter #(admits? r %)))]
      {:state {:epoch (:epoch snap) :cursor (max cur head) :from-start? from-start?}
       :lines (mapv format-line fresh)})))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn tail!
  "Poll until `continue?` says stop or the snapshot is unreadable
   `max-misses` polls in a row. Ports: :load! -> snap|nil (a throw is a
   miss), :emit! line, :sleep! ms, :continue? -> bool, and optional
   :muted? -> bool (a throw is not muted). While :muted? holds and the
   watcher is seeded, the poll HOLDS its cursor: nothing is printed and
   nothing is skipped, so what arrived while muted prints once the mute
   lifts (hive-agent.sixth-sense.silence). Returns the final state, with
   :failed :snapshot-unreadable when it gave up."
  [{:keys [load! emit! sleep! continue? max-misses muted?]} receptor from-start? interval-ms]
  (let [limit (long (or max-misses default-max-misses))]
    (loop [state (initial-state from-start?) misses 0]
      (let [hold?   (and muted? (some? (:cursor state))
                         (try (boolean (muted?)) (catch Exception _ false)))
            snap    (when-not hold? (try (load!) (catch Exception _ nil)))
            misses' (cond hold? misses (nil? snap) (inc misses) :else 0)
            {state' :state lines :lines} (if hold? {:state state :lines []} (step snap state receptor))]
        (doseq [l lines] (emit! l))
        (cond
          (>= misses' limit) (assoc state' :failed :snapshot-unreadable)
          (continue?)        (do (sleep! interval-ms) (recur state' misses'))
          :else              state')))))

(defn file-loader
  "A :load! port over the snapshot at `path`. It re-reads the file only when
   its mtime or size changed, and answers nil while the file is absent or
   unreadable. Boundary."
  [path]
  (let [cache (atom nil)]
    (fn []
      (let [f (io/file path)]
        (when (.exists f)
          (let [k [(.lastModified f) (.length f)]]
            (if (= k (:key @cache))
              (:snap @cache)
              (let [snap (read-snapshot (slurp f))]
                (reset! cache {:key k :snap snap})
                snap))))))))

(defn default-path
  "AGENT_SIXTH_SENSE_PATH env, else ~/.local/share/hive-agent/sixth-sense.edn.
   The JVM's config.edn override is not read here. `ss monitor` always
   passes --path."
  []
  (or (not-empty (System/getenv "AGENT_SIXTH_SENSE_PATH"))
      (str (System/getProperty "user.home") "/.local/share/hive-agent/sixth-sense.edn")))

(defn mute-ids
  "The ids a watcher with `receptor` is muted by: its --parent when that is a
   coordinator id. `ss monitor` sets --parent to the CALLER, so it names
   whose monitor this is. --agents only scopes what it hears (possibly
   another coordinator's lings), so it never mutes it. Pure."
  [{:keys [parent]}]
  (if (and (string? parent) (str/starts-with? parent "coordinator:")) #{parent} #{}))

(defn muted-by?
  "Does mute file TEXT (an EDN map {id {:until ms ...}}) mute any of `ids` at
   `now`? Unreadable text mutes nothing. Pure (the shape of
   hive-agent.sixth-sense.silence/active-mutes)."
  [text ids now]
  (let [v (try (edn/read-string {:default tagged-literal} (str text)) (catch Exception _ nil))]
    (boolean (and (map? v)
                  (some (fn [id] (let [u (:until (get v id))]
                                   (and (integer? u) (> u now))))
                        ids)))))

(defn mute-path
  "AGENT_SS_MUTE_PATH env, else ~/.local/state/hive-agent/ss-mutes.edn
   (hive-agent.sixth-sense.silence/mute-path)."
  []
  (or (not-empty (System/getenv "AGENT_SS_MUTE_PATH"))
      (str (System/getProperty "user.home") "/.local/state/hive-agent/ss-mutes.edn")))

(defn mute-checker
  "A :muted? port over the mute file at `path` for `ids`, or nil when no id
   can be muted. Re-reads only when the file changed. Boundary."
  [path ids]
  (when (seq ids)
    (let [cache (atom nil)]
      (fn []
        (let [f (io/file path)]
          (and (.exists f)
               (let [k [(.lastModified f) (.length f)]
                     t (if (= k (:key @cache))
                         (:text @cache)
                         (let [t (slurp f)] (reset! cache {:key k :text t}) t))]
                 (muted-by? t ids (System/currentTimeMillis)))))))))

(defn -main
  [& argv]
  (let [{:keys [error path receptor from-start? interval-ms max-misses]} (parse-args argv)]
    (if error
      (do (binding [*out* *err*] (println "ss-monitor:" error)) (System/exit 2))
      (let [path  (or path (default-path))
            final (tail! {:load!      (file-loader path)
                          :emit!      (fn [l] (println l) (flush))
                          :sleep!     #(Thread/sleep (long %))
                          :continue?  (constantly true)
                          :muted?     (mute-checker (mute-path) (mute-ids receptor))
                          :max-misses max-misses}
                         receptor from-start? interval-ms)]
        (binding [*out* *err*]
          (println (str "ss-monitor: snapshot " path " unreadable for " max-misses
                        " polls in a row; giving up")))
        (System/exit (if (:failed final) 1 0))))))
