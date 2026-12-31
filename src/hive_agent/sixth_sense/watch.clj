;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.watch
  "The shell side of `ss monitor`: tail the sixth-sense snapshot READ-ONLY and
   print one line per new matching sense, for Claude Code Monitor, tmux or a
   vessel.

   Stratified:
     pure      `format-line`, `step` (snapshot x state x receptor -> lines),
               `parse-args`, `monitor-command` (the shell line `ss monitor`
               answers)
     boundary  `tail!` loops over INJECTED load/emit/sleep/continue ports;
               `-main` wires them to the EDN snapshot store and stdout.

   The watcher never writes the snapshot and owns no consumer cursor in it:
   its cursor lives in this process, so a watcher drains nothing from the
   coordinator's `ss drain` or `ss wait`. It starts at the log head (only NEW
   senses) unless told to start from the oldest retained one."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.store :as store]
            [hive-agent.sixth-sense.lineage :as lineage])
  (:import [java.time Instant]))

(def entrypoint
  "The JVM namespace `clojure -M -m <entrypoint>` runs. Kept for a host
   without babashka. `ss monitor` answers `bb-entrypoint` instead."
  "hive-agent.sixth-sense.watch")

(def bb-entrypoint
  "The babashka namespace (bb/hive_agent/ss_monitor.clj) that `ss monitor`'s
   command runs: the same tail, with no JVM."
  "hive-agent.ss-monitor")

(def default-interval-ms 1000)

(def max-text-chars
  "A sense's text is cut to this many characters on its line."
  300)

;; =============================================================================
;; Pure: one line per sense
;; =============================================================================

(defn- one-line
  "`s` with every run of whitespace (newlines included) collapsed to one
   space, trimmed, cut to `max-text-chars`. Pure."
  [s]
  (let [flat (->> (str/split (str s) #"\s+") (remove str/blank?) (str/join " "))]
    (if (> (count flat) max-text-chars)
      (str (subs flat 0 max-text-chars) "...")
      flat)))

(defn format-line
  "A Sense as one line: `<iso-instant> <class> <agent> [<project>] <text>`.
   Never contains a newline. Pure."
  [{:sense/keys [at class agent project text]}]
  (str/join " " (cond-> [(str (Instant/ofEpochMilli (long (or at 0))))
                         (core/class->wire (or class :sense/unknown))
                         (or agent "unknown")]
                  (not (str/blank? project)) (conj (str "[" project "]"))
                  true (conj (one-line text)))))

;; =============================================================================
;; Pure: the tail step
;; =============================================================================

(defn initial-state
  "The state a watcher starts with. `from-start?` reads from the oldest
   retained sense; otherwise the first snapshot only positions the cursor at
   its head. Pure."
  [from-start?]
  {:epoch nil :cursor nil :from-start? (boolean from-start?)})

(defn step
  "One tail step: `snap` (a loaded snapshot, or nil when the file is absent or
   unreadable) x `state` x `receptor` -> {:state state' :lines [string ...]}.
   Senses the receptor does not admit are skipped, never printed. A receptor
   naming agents is closed, each step, under the parent chain the retained
   senses record, so a grandchild spawned while watching is heard. A log
   whose epoch differs from the one the cursor came from is a NEW log: read
   it from the start. A cursor beyond the head (log reset under it)
   likewise. A nil or malformed snapshot changes nothing. Pure."
  [snap {:keys [epoch cursor from-start?] :as state} receptor]
  (let [log (:log snap)]
    (if-not (and (map? log) (vector? (:entries log)) (pos-int? (:next log)))
      {:state state :lines []}
      (let [head     (slog/cursor log)
            reset?   (and (some? epoch) (not= epoch (slog/epoch log)))
            cur      (cond reset?          0
                           (nil? cursor)   (if from-start? 0 head)
                           (> cursor head) 0
                           :else           cursor)
            receptor (some-> receptor
                             (lineage/expand (lineage/sense-parents (map second (:entries log)))))
            batch    (slog/since log cur receptor)]
        {:state {:epoch (slog/epoch log) :cursor (:cursor batch) :from-start? from-start?}
         :lines (mapv format-line (:senses batch))}))))

;; =============================================================================
;; Boundary: the tail loop
;; =============================================================================

(def default-max-misses
  "Consecutive unreadable snapshot polls after which a watcher gives up."
  60)

(defn tail!
  "Tail until `continue?` says stop, or until the snapshot cannot be read
   `max-misses` polls in a row. Ports, all injected:
     :load!       -> the current snapshot or nil (read-only)
     :emit!       line -> any
     :sleep!      ms -> any
     :continue?   -> boolean, asked after each poll
     :max-misses  consecutive unreadable polls before giving up (default
                  `default-max-misses`)
   `receptor` is a core receptor; `from-start?` as `initial-state`. A load
   that throws or answers nil is a missed poll; a readable one resets the
   count. Returns the final state, carrying :failed :snapshot-unreadable
   when the watch gave up."
  [{:keys [load! emit! sleep! continue? max-misses]} receptor from-start? interval-ms]
  (let [limit (long (or max-misses default-max-misses))]
    (loop [state (initial-state from-start?) misses 0]
      (let [snap    (try (load!) (catch Exception _ nil))
            misses' (if (nil? snap) (inc misses) 0)
            {state' :state lines :lines} (step snap state receptor)]
        (doseq [l lines] (emit! l))
        (cond
          (>= misses' limit) (assoc state' :failed :snapshot-unreadable)
          (continue?)        (do (sleep! interval-ms) (recur state' misses'))
          :else              state')))))

;; =============================================================================
;; Pure: argv <-> receptor, the shell command
;; =============================================================================

(defn- split-list
  [s]
  (->> (str/split (str s) #",") (map str/trim) (remove str/blank?) vec))

(defn- parse-flags
  "argv -> [{flag value} nil] or [nil error]. `--from-start` is a bare flag
   (value true); every other flag takes a value. Pure."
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

(def ^:private known-flags
  #{"--path" "--parent" "--agents" "--projects" "--classes" "--interval-ms" "--from-start"})

(defn parse-args
  "argv -> {:path s? :receptor r :from-start? bool :interval-ms n} or
   {:error msg}. Flags: --path FILE, --parent ID, --agents a,b (and their
   lineage), --projects a,b, --classes a,b, --from-start, --interval-ms N.
   Pure."
  [argv]
  (let [[flags error] (parse-flags argv)
        unknown (when flags (first (remove known-flags (keys flags))))
        n       (when (get flags "--interval-ms")
                  (try (Long/parseLong (get flags "--interval-ms")) (catch Exception _ -1)))]
    (cond
      error   {:error error}
      unknown {:error (str "unknown flag " unknown)}
      (and n (not (pos? n))) {:error "--interval-ms needs a positive integer"}
      :else
      (cond-> {:from-start? (boolean (get flags "--from-start"))
               :interval-ms (or n default-interval-ms)
               :receptor    (core/->receptor
                             (cond-> {}
                               (get flags "--parent")   (assoc "parent" (get flags "--parent"))
                               (get flags "--agents")   (assoc "agents" (split-list (get flags "--agents")))
                               (get flags "--projects") (assoc "projects" (split-list (get flags "--projects")))
                               (get flags "--classes")  (assoc "classes" (split-list (get flags "--classes")))))}
        (get flags "--path") (assoc :path (get flags "--path"))))))

(defn shell-quote
  "`s` as one POSIX shell word, single-quoted. Pure."
  [s]
  (str "'" (str/replace (str s) "'" "'\\''") "'"))

(defn monitor-command
  "The shell command `ss monitor` answers: `bb -cp <root>/bb -m
   hive-agent.ss-monitor --path <snapshot> [--parent ..] [--agents ..]
   [--projects ..] [--classes ..] [--text ..]`. It is a babashka process
   (about 60-100 MB RSS); it starts no JVM and resolves no deps. `-cp`
   overrides any bb.edn, so the command runs from any directory. The
   `clojure -M -m hive-agent.sixth-sense.watch` it replaced was a JVM
   (0.5-1 GB) per watcher. `root` is the hive-agent checkout. When it is nil
   (loaded from a jar), the command expects hive-agent.ss-monitor on bb's
   own classpath. `receptor` is the {:parent :projects :classes :agents} the
   `ss` verbs apply, plus an optional :text substring. Pure."
  [{:keys [root path receptor]}]
  (let [{:keys [parent projects classes agents text]} receptor
        flags (cond-> ["--path" (shell-quote path)]
                (not (str/blank? parent)) (into ["--parent" (shell-quote parent)])
                (seq agents)   (into ["--agents" (shell-quote (str/join "," (sort agents)))])
                (seq projects) (into ["--projects" (shell-quote (str/join "," projects))])
                (seq classes)  (into ["--classes" (shell-quote (str/join "," (map core/class->wire classes)))])
                (not (str/blank? text)) (into ["--text" (shell-quote text)]))
        cp    (when-not (str/blank? root) ["-cp" (shell-quote (str root "/bb"))])]
    (str/join " " (concat ["bb"] cp ["-m" bb-entrypoint] flags))))

(defn monitor-answer
  "Pure wire answer of `ss monitor`: the ready shell `command` that tails the
   snapshot at `path` read-only, one line per new sense `receptor` (a map of
   :parent :projects :classes :agents, as the `ss` verbs apply it) admits,
   with the receptor and snapshot it was built for."
  [{:keys [root path receptor] :as spec}]
  (let [{:keys [parent projects classes agents]} receptor]
    {"command"  (monitor-command spec)
     "receptor" (cond-> {"parent"   parent
                         "projects" (some-> projects seq sort vec)
                         "classes"  (some->> classes seq (map core/class->wire) sort vec)}
                  (seq agents) (assoc "agents" (vec (sort agents)))
                  (not (str/blank? (:text receptor))) (assoc "text" (:text receptor)))
     "snapshot" path
     "output"   "one line per new matching sense: <iso-instant> <class> <agent> [<project>] <text>"
     "note"     "read-only babashka tail, no JVM: moves no consumer cursor, starts at the log head and never replays the retained log, even when the snapshot was unreadable at start (add --from-start to replay it)"}))

(defn project-root
  "The hive-agent checkout this namespace was loaded from (the directory
   holding `src`), or nil when it came from a jar. Boundary: reads the
   classpath."
  []
  (when-let [url (io/resource "hive_agent/sixth_sense/watch.clj")]
    (when (= "file" (.getProtocol url))
      (some-> (io/file (.toURI url)) .getParentFile .getParentFile .getParentFile .getParentFile .getPath))))

(defn exit-code
  "The process exit status for a finished tail state: 1 when the watch
   failed, else 0. Pure."
  [state]
  (if (:failed state) 1 0))

(defn -main
  "`clojure -M -m hive-agent.sixth-sense.watch [flags]`: print one line per
   new matching sense until killed. Exits 2 on bad flags and 1, with the
   reason on stderr, when the snapshot stays unreadable. See `parse-args`."
  [& argv]
  (let [{:keys [error path receptor from-start? interval-ms]} (parse-args argv)]
    (if error
      (do (binding [*out* *err*] (println error)) (System/exit 2))
      (let [path  (or path (store/default-path))
            st    (store/edn-file-store path)
            final (tail! {:load!     #(store/load-snapshot st)
                          :emit!     (fn [l] (println l) (flush))
                          :sleep!    #(Thread/sleep (long %))
                          :continue? (constantly true)}
                         receptor from-start? interval-ms)]
        (binding [*out* *err*]
          (println (str "ss watch: snapshot " path " unreadable for " default-max-misses
                        " polls in a row; giving up")))
        (System/exit (exit-code final))))))
