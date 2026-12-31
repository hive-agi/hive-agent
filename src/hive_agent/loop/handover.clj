;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.handover
  "What a run its lease ended leaves behind: its run id, the work in its work
   trees that nobody else can see yet, and the exact call that continues it.

   A run that ran out of time or turns is not finished, and its coordinator
   used to learn that by looking for the worktree. `attach` puts the facts on
   the result under :handover and in its text, so the exit says how to go on.

   Stratification: L1 lease-ended? .. text (pure), L2 git-tree, attach."
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.loop.worked-trees :as worked]
            [taoensso.timbre :as log]))

(def lease-endings
  "Result keys of a run that a lease or its hard limit ended."
  [:time-budget? :context-budget? :max-turns? :timeout])

(def max-items
  "Commits and files read per work tree."
  50)

(def shown-items
  "Commits and files a text names per work tree."
  5)

(def read-timeout-ms
  "How long an exit waits for git."
  10000)

;; =============================================================================
;; L1: pure
;; =============================================================================

(defn lease-ended?
  "Whether `result` is that of a run its lease ended. Pure."
  [result]
  (boolean (some #(get result %) lease-endings)))

(defn- next-name
  "The name of the run that continues `agent-id`: x -> x-r1 -> x-r2."
  [agent-id]
  (let [s (str agent-id)
        i (str/last-index-of s "-r")
        n (when i (parse-long (subs s (+ i 2))))]
    (if n (str (subs s 0 i) "-r" (inc n)) (str s "-r1"))))

(def spawn-keys
  "The config of a run that its continuation must be started with as well:
   without it a resume takes the host's default vendor and bounds."
  [:requested-model :model :provider :effort :time-budget-ms :turn-budget :token-budget])

(defn- wire
  "`v` as the swarm tool takes it: keywords named, map keys in snake case and
   without their question mark. Pure."
  [v]
  (cond (keyword? v) (name v)
        (map? v)     (into {} (for [[k x] v :when (and (some? x) (not (fn? x)))]
                                [(keyword (str/replace (str/replace (name k) "-" "_") "?" "")) (wire x)]))
        :else        v))

(defn resume-call
  "The spawn that continues the run on the same model and bounds (`spawned`, its
   `spawn-keys`), as the arguments of the swarm tool. Pure."
  [{:keys [agent-id cwd scope spawned]}]
  (let [{:keys [run-id kanban-task-id]} scope
        {:keys [requested-model model provider effort time-budget-ms turn-budget token-budget]} spawned]
    (into (array-map :command "agent spawn" :type "ling" :name (next-name agent-id)
                     :resume {:run_id run-id})
          (for [[k v] [[:cwd cwd] [:kanban_task_id kanban-task-id] [:model (or requested-model model)]
                       [:provider provider] [:effort effort] [:time_budget_ms time-budget-ms]
                       [:turn_budget turn-budget] [:token_budget token-budget]]
                :when (some? v)]
            [k (wire v)]))))

(defn- counted
  "\"3 files not committed: a, b, c\" for `items`, nil when there are none."
  [items one many what]
  (when-let [n (and (seq items) (count items))]
    (str (if (>= n (long max-items)) (str "at least " n) n) " " (if (= 1 n) one many) " " what ": "
         (str/join ", " (take shown-items items))
         (when (> n (long shown-items)) ", ..."))))

(defn- tree-line [{:keys [dir branch unpushed dirty unread?]}]
  (if unread?
    (str dir ": git did not answer, so look there before you remove it")
    (str dir " (" branch "): "
         (or (not-empty (str/join "; " (remove nil? [(counted unpushed "commit" "commits" "not pushed")
                                                     (counted dirty "file" "files" "not committed")])))
             "everything is pushed"))))

(defn- unknown-line
  "What to say when not every write of the run could be placed: nobody looked at
   that work."
  [{:keys [cwd card trees unplaced?]}]
  (str (if (seq trees) "one more work tree may hold new commits: " "its work tree is unknown: ")
       (if unplaced?
         "a command of it spoke of a commit that git did not show"
         "no write of it was recorded")
       (when cwd (str " (started in " cwd ")"))
       ". There may be work that is not pushed: "
       (if card (str "read card " card) "ask who spawned it")
       " before you remove a work tree"))

(defn- maybe-line
  "The line of a tree that got commits while the run worked, not surely its own."
  [{:keys [dir branch unpushed unread?]}]
  (str "one more work tree may hold new commits, " dir
       (if unread?
         ": git did not answer"
         (str " on " branch ": " (counted unpushed "commit" "commits" "not pushed")))
       ". Its HEAD moved while this run worked, perhaps by another hand"))

(defn text
  "`handover` in words, one line per fact, joined by `separator`. The resume call
   comes first, since a shout is cut at its end. Pure."
  [{:keys [run-id trees maybe-trees resume unplaced? fresh-ling? card] :as handover} separator]
  (str/join separator
            (concat [(str "[HANDOVER] run " run-id " was ended by its lease, not finished")]
                    (when resume
                      [(str "to continue it: swarm " (json/write-str resume :escape-slash false))])
                    (when fresh-ling?
                      [(str "to continue the work: start a fresh ling in the same workspace"
                            (when card (str " with card " card)) "; do not resume this context")])
                    (map tree-line trees)
                    (map maybe-line maybe-trees)
                    (when (or unplaced? (empty? trees)) [(unknown-line handover)]))))

;; =============================================================================
;; L2: boundary
;; =============================================================================

(defn- git-lines
  "Stdout lines of `git args` in `dir`, or nil when git failed."
  [dir & args]
  (let [{:keys [exit out]} (apply sh/sh "git" "--no-optional-locks" "-C" (str dir) args)]
    (when (zero? exit) (remove str/blank? (str/split-lines out)))))

(defn git-tree
  "{:dir :branch :unpushed [\"sha subject\"] :dirty [path]} of the work tree at
   `dir`, at most `max-items` of each, or nil when git could not say all of it.
   Unpushed is what no remote-tracking branch holds."
  [dir]
  (when-let [top (first (git-lines dir "rev-parse" "--show-toplevel"))]
    (let [log    (git-lines dir "log" "-n" (str max-items) "--format=%h %s" "HEAD" "--not" "--remotes")
          status (git-lines dir "status" "--porcelain" "--untracked-files=normal")]
      (when (and log status)
        {:dir      top
         :branch   (first (git-lines dir "rev-parse" "--abbrev-ref" "HEAD"))
         :unpushed (vec log)
         :dirty    (into [] (comp (map #(subs % 3)) (take max-items)) status)}))))

(defn- read-trees
  "The work trees `dirs`, each read on its own within one `read-timeout-ms`; one
   that git does not answer for is {:dir :unread? true}."
  [{:keys [tree-fn]} dirs]
  (let [read-one (fn [dir]
                   (try ((or tree-fn git-tree) dir)
                        (catch Throwable t
                          (log/debug t "[handover] work tree unreadable" {:dir dir})
                          nil)))
        reading  (mapv (fn [dir] [dir (future (read-one dir))]) dirs)
        end      (+ (tb/steady-clock) (long read-timeout-ms))]
    (mapv (fn [[dir answer]]
            (or (deref answer (max 0 (- end (tb/steady-clock))) nil)
                (do (future-cancel answer) {:dir dir :unread? true})))
          reading)))

(defn- out-of-lease?
  "Whether the run of `budget*` ended with `result` because its lease did: also
   when the last call it was given failed."
  [result budget*]
  (or (lease-ended? result)
      (boolean (and (:error result) (some-> budget* deref :ending?)))))

(defn attach
  "`result` with its :handover, and the handover's text after its own, when a
   lease ended the started run `run` {:agent-id :cwd :scope :spawned :budget*
   :started? :resumable? :tree-fn}; any other result unchanged. Its :trees are the
   ones the run wrote to, its :maybe-trees those that may be (worked/uncertain)
   and hold commits that are not pushed. Never throws."
  [result {:keys [agent-id scope cwd started? resumable? budget*] :as run}]
  (if-not (and started? (out-of-lease? result budget*))
    result
    (try
      (let [sure           (sort (worked/current agent-id))
            [trees others] (split-at (count sure)
                                     (read-trees run (concat sure (sort (worked/uncertain agent-id)))))
            maybe          (filterv #(or (:unread? %) (seq (:unpushed %))) others)
            handover       (cond-> {:run-id (:run-id scope) :trees (vec trees)
                                    :cwd cwd :card (:kanban-task-id scope)}
                             (seq maybe) (assoc :maybe-trees maybe)
                             (:context-budget? result) (assoc :fresh-ling? true)
                             (and resumable? (not (:context-budget? result)))
                             (assoc :resume (resume-call run))
                             (worked/unplaced? agent-id) (assoc :unplaced? true))]
        (-> result
            (assoc :handover handover)
            (update :result #(str (when (seq %) (str % "\n\n")) (text handover "\n")))))
      (catch Throwable t
        (log/warn t "[handover] not attached" {:agent-id agent-id})
        result))))
