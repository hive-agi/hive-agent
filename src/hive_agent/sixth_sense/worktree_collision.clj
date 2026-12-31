;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.worktree-collision
  "S8 worktree collision: two agents or cider sessions of DIFFERENT owners
   working in one worktree (or on one branch of one repository). Seen
   2026-11-22: cc-pccr-r1 (6fe2d4c2's lane) was resumed into 72216f39's
   hive-wt/swr-1114-java-invocation, and both lanes pushed to #321's branch.

   OWNER. An occupant's owner set is #{its id, its parent}: a ling answers to
   the coordinator that spawned it, a cider session to the agent that asked
   for it. Two occupants of one unit collide when their owner sets are
   DISJOINT, so a coordinator and its own lings never collide. The worktree's
   recorded owner (hive-git `ship worktree enter owner=`) joins as an
   occupant only when it can be told apart from a dead ling: when it is a
   live ling of the registry (its parent is then known) or a coordinator id.
   The default owner \"hive-git\" names nobody.

   Pure      `units`, `collisions`, `newly-collided`, `collision-shout`,
             `ownership-refusal`.
   Ports     the worktree lister of hive-agent.sixth-sense.git-progress, the
             ling registry (liveness/ISpawnSource, statuses kept), and
             ICiderSessions (hive-emacs' published cider registry, soft).
   Boundary  CollisionSource (collect/IShoutSource): one :worktree-collision
             shout per NEW collision; `check-resume` is what `agent spawn`
             with `resume` calls before it reuses a worktree.

   Config: config.edn [:services :agent :sixth-sense :worktree-collision]
     {:enabled? false :interval-ms 60000 :root \"~/PP/hive\"}"
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.git-progress :as gp]
            [hive-agent.sixth-sense.liveness :as liveness]
            [taoensso.timbre :as log])
  (:import [java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit]))

(def event-type :worktree-collision)
(def default-interval-ms 60000)

;; =============================================================================
;; Pure
;; =============================================================================

(defn- blank->nil [s] (when (and (string? s) (not (str/blank? s))) s))

(defn- trim-slash [p] (some-> (blank->nil p) (str/replace #"/+$" "")))

(defn- inside? [path dir]
  (let [d (trim-slash dir)]
    (boolean (and path d (or (= path d) (str/starts-with? d (str path "/")))))))

(def unowned
  "Owner records that name nobody: hive-git's default owner."
  #{"hive-git"})

(defn coordinator-id? [s] (boolean (and (string? s) (str/starts-with? s "coordinator:"))))

(defn owner-set
  "The ids an occupant answers to: itself and its parent (and, for a
   spawner, the ling it resumes). Pure."
  [{:keys [agent parent ling]}]
  (into #{} (keep blank->nil) [agent parent ling]))

(def ended-statuses #{:terminated :dead :killed :exited "terminated" "dead" "killed" "exited"})

(defn- live-ling? [l] (and (blank->nil (:agent l)) (not (contains? ended-statuses (:status l)))))

(defn units
  "The worktrees of `worktrees` with their occupants:
   [{:path :repo :branch :occupants [{:kind :ling|:cider|:record :agent :parent}]}].
   A ling occupies the worktree its :cwd is in, a cider session the one its
   :project-dir is in, and the owner record its own worktree (see the ns
   doc). Pure."
  [worktrees lings sessions]
  (let [lings (filter live-ling? lings)
        by-id (into {} (map (juxt :agent identity)) lings)]
    (->> worktrees
         (remove #(or (gp/wt % :main?) (gp/wt % :bare?) (gp/wt % :prunable?)))
         (keep (fn [w]
                 (let [path  (trim-slash (gp/wt w :path))
                       owner (blank->nil (gp/wt w :owner))
                       rec   (when (and owner (not (unowned owner)))
                               (cond (by-id owner)            {:kind :record :agent owner
                                                               :parent (:parent (by-id owner))}
                                     (coordinator-id? owner)  {:kind :record :agent owner}))
                       occ   (concat
                              (for [l lings :when (inside? path (:cwd l))]
                                {:kind :ling :agent (:agent l) :parent (blank->nil (:parent l))})
                              (for [s sessions :when (inside? path (:project-dir s))]
                                {:kind :cider :agent (str "cider:" (:name s))
                                 :parent (blank->nil (:agent-id s))})
                              (when rec [rec]))]
                   (when path
                     {:path path :repo (gp/wt w :repo) :branch (blank->nil (gp/wt w :branch))
                      :occupants (vec (distinct occ))}))))
         (sort-by :path)
         vec)))

(defn- disjoint? [a b] (empty? (set/intersection (owner-set a) (owner-set b))))

(defn collision
  "The collision of `unit`, or nil: its occupants grouped by owner when two
   of them have disjoint owner sets. -> {:path :repo :branch :owners
   [[ids...] ...] :occupants [...]}. Pure."
  [{:keys [occupants] :as unit}]
  (let [groups (reduce (fn [gs o]
                         (if-let [i (first (keep-indexed (fn [i g] (when (some #(not (disjoint? o %)) g) i)) gs))]
                           (update gs i conj o)
                           (conj gs [o])))
                       [] occupants)]
    (when (> (count groups) 1)
      (assoc (select-keys unit [:path :repo :branch])
             :owners (mapv (fn [g] (vec (sort (distinct (mapcat owner-set g))))) groups)
             :occupants occupants))))

(defn collisions
  "Every collision among `units`, by path. Pure."
  [units]
  (into [] (keep collision) units))

(defn collision-key [c] [(:path c) (set (:owners c))])

(defn newly-collided
  "The collisions of `cur` whose key `prev-keys` lacks (nil = the first poll,
   which reports every collision: a collision is a call for attention, not a
   delta to seed). Pure."
  [prev-keys cur]
  (vec (remove #(contains? (or prev-keys #{}) (collision-key %)) cur)))

(defn- short-path [p] (some-> p (str/split #"/") last))

(defn collision-shout
  "The shout a collision is perceived through. Speaks as the occupant that
   came LAST in the registry order (the one most likely to be the
   intruder), addressed to its parent. Pure."
  [{:keys [path repo branch owners occupants] :as c} now]
  (let [speaker (last (filter #(= :ling (:kind %)) occupants))]
    {:agent-id   (or (:agent speaker) "worktree-collision")
     :event-type event-type
     :shout-id   (str "worktree-collision:" path "@" (str/join "|" (map #(str/join "," %) (sort-by str owners))))
     :parent-id  (:parent speaker)
     :project-id (gp/repo-name repo)
     :timestamp  now
     :message    (str "worktree-collision: " (short-path path) (when branch (str " (" branch ")"))
                      " is worked by " (count owners) " owners: "
                      (str/join " vs " (map #(str/join "+" %) owners))
                      ". One lane must leave it, or hand it over.")
     :data       {:worktree-collision {:path path :repo repo :branch branch
                                       :owners (str/join " vs " (map #(str/join "+" %) owners))}
                  :collision (assoc c :occupants (mapv #(select-keys % [:kind :agent :parent]) occupants))}}))

(defn ownership-refusal
  "Pure: the refusal of a spawn by `spawner` {:agent :parent} that resumes
   into worktree `unit`, or nil when it may. Refused when a live occupant (or
   the owner record) of the worktree has an owner set disjoint from the
   spawner's, unless `steal?`."
  [unit spawner steal?]
  (when-not steal?
    (let [foreign (filterv #(disjoint? spawner %) (:occupants unit))]
      (when (seq foreign)
        (str "agent spawn refused, nothing was spawned: resume would reuse worktree "
             (:path unit) (when (:branch unit) (str " (" (:branch unit) ")"))
             ", which belongs to another owner: "
             (str/join ", " (map #(str (:agent %) (when (:parent %) (str " of " (:parent %)))
                                       " [" (name (:kind %)) "]")
                                 foreign))
             ". Resume it from that owner, give the ling another cwd (its own worktree), "
             "or pass steal_claim=true after the owner hands it over.")))))

;; =============================================================================
;; Ports
;; =============================================================================

(defprotocol ICiderSessions
  (sessions [this] "Every live cider session as [{:name :agent-id :project-dir :status}], or []."))

(defn- soft [sym] (try (requiring-resolve sym) (catch Throwable _absent nil)))

(def ^:private failed-cider #{"error" "timeout" "stale"})

(defrecord PublishedCiderSessions []
  ICiderSessions
  (sessions [_]
    (if-let [read (soft 'hive-emacs.cider.spawn/read-registry)]
      (try (into [] (remove #(failed-cider (:status %))) (vals (read)))
           (catch Throwable _ []))
      [])))

(defn published-cider-sessions [] (->PublishedCiderSessions))

(defn host-lings
  "The ling registry with statuses: liveness/slave->spawn plus :status."
  []
  (when-let [f (liveness/host-slaves-fn)]
    (try (mapv (fn [s] (assoc (liveness/slave->spawn s) :status (:slave/status s))) (f))
         (catch Throwable _ nil))))

;; =============================================================================
;; Boundary: the resume ownership check
;; =============================================================================

(defn worktree-of
  "The worktree (hive-git map) `dir` lies in, read through hive-git for that
   one repository, or nil (no hive-git, not a worktree)."
  [dir]
  (let [main  (soft 'hive-git.worktree/main-checkout)
        all   (soft 'hive-git.worktree/all-worktrees)
        ->cli (soft 'hive-git.adapter.cli/->cli)]
    (when (and main all ->cli (blank->nil dir))
      (try (let [git  (->cli {:timeout-ms 10000})
                 repo (main git dir)]
             (when repo
               (->> (all git repo)
                    (map #(assoc % :worktree/repo repo))
                    (filter #(inside? (trim-slash (gp/wt % :path)) dir))
                    (sort-by #(- (count (str (gp/wt % :path)))))
                    first)))
           (catch Throwable t (log/debug t "[worktree-collision] worktree lookup failed" dir) nil)))))

(defn check-resume
  "What `agent spawn` with `resume` calls before it reuses a worktree: the
   refusal string, or nil to proceed. `req` {:cwd :agent :parent :ling
   :steal?}: the spawner (:agent, its :parent) and the ling it resumes
   (:ling, whose own earlier run in the worktree is no other owner).
   `ports` {:worktree-of :lings :cider} default to the live ones. A cwd
   that is no worktree, or facts that cannot be read, never refuse."
  ([req] (check-resume req {}))
  ([{:keys [cwd agent ling parent steal?]} {:keys [worktree-of lings cider]
                                            :or   {worktree-of worktree-of}}]
   (when-let [w (and (blank->nil cwd) (worktree-of cwd))]
     (let [lings (remove #(= ling (:agent %)) (or lings (host-lings) []))
           ss    (sessions (or cider (published-cider-sessions)))
           unit  (first (units [w] lings ss))]
       (when unit (ownership-refusal unit {:agent agent :parent parent :ling ling} steal?))))))

;; =============================================================================
;; Boundary: the source
;; =============================================================================

(defn tick!
  "One poll: list worktrees, lings and cider sessions, push one shout per
   new collision into the sink, remember the collisions. Returns the shouts."
  [{:keys [lister lings-fn cider root seen* sink* clock]}]
  (if-let [wts (gp/list-worktrees lister {:root root})]
    (let [cur    (collisions (units wts (or (lings-fn) []) (sessions cider)))
          fresh  (newly-collided @seen* cur)
          now    (clock)
          shouts (mapv #(collision-shout % now) fresh)]
      (reset! seen* (into #{} (map collision-key) cur))
      (when-let [sink @sink*] (doseq [s shouts] (sink s)))
      shouts)
    []))

(defn- start-ticker! [source interval-ms]
  (let [ex (Executors/newSingleThreadScheduledExecutor
            (reify ThreadFactory
              (newThread [_ r] (doto (Thread. ^Runnable r "sixth-sense-worktree-collision") (.setDaemon true)))))]
    (.scheduleWithFixedDelay ex ^Runnable (fn [] (try (tick! source)
                                                      (catch Throwable t (log/warn t "[sixth-sense] collision tick failed"))))
                             0 (long interval-ms) TimeUnit/MILLISECONDS)
    ex))

(defrecord CollisionSource [lister lings-fn cider root interval-ms clock seen* sink* ticker*]
  collect/IShoutSource
  (attach! [this sink]
    (when-not @sink*
      (reset! sink* sink)
      (when (and interval-ms (pos? interval-ms))
        (reset! ticker* (start-ticker! this interval-ms))))
    this)
  (detach! [this]
    (when-let [^ScheduledExecutorService ex @ticker*] (.shutdownNow ex) (reset! ticker* nil))
    (reset! sink* nil)
    this)
  collect/IAttachReport
  (source-id [_] :worktree-collision)
  (attached? [_] (some? @sink*)))

(defn collision-source
  "A collision watch. Options: :lister, :lings-fn (0-arity), :cider
   (ICiderSessions), :root, :interval-ms (nil or 0 = the caller drives
   `tick!`), :clock."
  ([] (collision-source {}))
  ([opts]
   (->CollisionSource (or (:lister opts) (gp/hive-git-lister))
                      (or (:lings-fn opts) host-lings)
                      (or (:cider opts) (published-cider-sessions))
                      (or (:root opts) gp/default-root)
                      (if (contains? opts :interval-ms) (:interval-ms opts) default-interval-ms)
                      (or (:clock opts) #(System/currentTimeMillis))
                      (atom nil) (atom nil) (atom nil))))

(defn configured
  "{:enabled? :interval-ms :root} of config.edn
   [:services :agent :sixth-sense :worktree-collision]."
  []
  (let [m (try (when-let [g (soft 'hive-mcp.config.core/get-in-config)]
                 (let [m (g [:services :agent :sixth-sense :worktree-collision])] (when (map? m) m)))
               (catch Throwable _ nil))
        c (gp/read-config m)]
    (assoc c :interval-ms (if (:interval-ms m) (:interval-ms c) default-interval-ms))))

(defn configured-sources
  "[the collision source] when config.edn enables it, else []."
  ([] (configured-sources (configured)))
  ([{:keys [enabled? root interval-ms]}]
   (if enabled? [(collision-source {:root root :interval-ms interval-ms})] [])))
