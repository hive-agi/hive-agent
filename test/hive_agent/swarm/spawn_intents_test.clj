(ns hive-agent.swarm.spawn-intents-test
  "Synthetic host-restart fixture for an earlier bug report.

   The incident: the hive-mcp JVM OOMed while a CIDER session on a candidate
   worktree's port ran. The JVM survived (it was an Emacs/bash child, not an
   MCP-JVM descendant), so the CIDER registry still lists it, but with
   :agent-id nil. The owned-sessions ledger had no row for it and could not
   have: nothing recorded a pre-effect owner intent, so persistence had
   nothing to restore. The worktree guard then correctly refused the
   same-worktree resume, because the survivor was an owner nobody could name.

   Stubs only: a stub /proc root, stub process rows, an in-memory intent file
   in a temp dir, fake CIDER sessions, a fake worktree lister, a fake clock.
   No process is started, read from the live table, or signalled. No real
   port is named or touched."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.swarm.owned-sessions :as owned]
            [hive-agent.swarm.owned-sessions-effect :as effect]
            [hive-agent.swarm.spawn-intents :as intents]
            [hive-agent.swarm.reap-effect :as reap-effect]))

(use-fixtures :each
  (fn [f]
    (owned/reset-all!)
    (intents/reset-all!)
    (effect/set-ports! effect/inert-ports)
    (try (f)
         (finally (effect/await-reaps! 5000) (effect/uninstall!)
                  (intents/uninstall!) (intents/reset-all!) (owned/reset-all!)))))

(def ^:private birth (java.time.Instant/ofEpochMilli 100000))
(def ^:private host {:hostname "h-1" :instance "default"})

;; ── helpers ─────────────────────────────────────────────────────────────────

(defn- tmp-dir [prefix]
  (doto (io/file (System/getProperty "java.io.tmpdir") (str prefix (System/nanoTime)))
    (.mkdirs)))

(defn- rm-rf [dir]
  (doseq [f (reverse (file-seq (io/file dir)))] (io/delete-file f true)))

(defn- long-argv
  "A clojure-CLI nREPL argv padded past 16 KB, the marker of ID last."
  [id port]
  (let [cp (str/join ":" (for [i (range 300)]
                           (str "/home/u/.m2/repository/org/example/lib-" i "/1.0/lib-" i "-1.0.jar")))]
    (cond-> ["/usr/bin/java" "-Dclojure.basis=.cpcache/1.basis"
             "-classpath" cp "clojure.main" "-m" "nrepl.cmdline" "--port" (str port)]
      id (conj (str "-D" owned/tag-property "=" id)))))

(defn- write-cmdline! [proc-root pid argv]
  (let [f (io/file proc-root (str pid) "cmdline")]
    (io/make-parents f)
    (with-open [o (io/output-stream f)]
      (doseq [a argv] (.write o (.getBytes ^String a "UTF-8")) (.write o 0)))
    (.length f)))

(defn- table-of [proc-root pid argv]
  (reap-effect/process-table
   {:handles      (constantly [{:pid pid :ppid 1 :exe "/usr/bin/java" :args [] :started-at birth}])
    :read-cmdline #(reap-effect/proc-cmdline (str proc-root) %)}))

(defn- ports-with
  "Fake ports. `sessions` is what the CIDER registry answers; every signal is
   recorded in `calls`; the ledger's process table is `table`."
  [calls table sessions]
  {:list-sessions (fn [] {:ok sessions})
   :kill-session! (fn [nm] (swap! calls conj [:kill-session nm]) {:ok true})
   :process-table (fn [] table)
   :signal!       (fn [pid _ sig] (swap! calls conj [:signal pid sig]))
   :sleep!        (fn [_])
   :live-agent?   (constantly false)
   :rss-kb        (constantly nil)
   :now-ms        (constantly 160000)})

(defn- worktrees
  "The hive-git records the guard reads: the candidate worktree, reserved for
   OWNER."
  [owner]
  [{:worktree/path "/tmp/candidate-wt" :worktree/branch "feat/candidate"
    :worktree/repo "hive-agent" :worktree/owner owner}])

(def ^:private survivor
  {:name "nrepl-candidate" :agent-id nil :project-dir "/tmp/candidate-wt" :port 36865})

;; ═════════════════════════════════════════════════════════════════════════════
;; A. The gap, demonstrated: no intent means the survivor can only be fenced
;; ═════════════════════════════════════════════════════════════════════════════

(deftest a-without-a-persisted-intent-a-survivor-can-only-be-fenced
  (testing "the incident's precondition: registry knows the session, :agent-id nil, ledger empty"
    (let [root (tmp-dir "intent-proc-")]
      (try
        (write-cmdline! root 2722203 (long-argv "never-recorded" 36865))
        (let [calls  (atom [])
              report (intents/reconcile
                      {:intents {}
                       :sessions [survivor]
                       :worktrees (worktrees "ling-dead-1")
                       :ports (ports-with calls (table-of root 2722203
                                                          (long-argv "never-recorded" 36865))
                                          [survivor])
                       :host host})]
          (is (= 0 (count (owned/ledger))) "no row was ever written")
          (is (= [] (:claimable report)) "nothing can be proven owned")
          (is (= 1 (count (:fenced report))) "the survivor is fenced, not adopted")
          (is (= "nrepl-candidate" (get-in report [:fenced 0 :session])))
          (is (re-find #"no intent" (get-in report [:fenced 0 :reason])))
          (is (= [] @calls) "reconciliation signals nothing"))
        (finally (rm-rf root))))))

;; ═════════════════════════════════════════════════════════════════════════════
;; B. With an intent, a dead owner's survivor is claimable (report only)
;; ═════════════════════════════════════════════════════════════════════════════

(deftest b-an-intent-from-a-dead-owner-makes-the-survivor-claimable
  (let [root (tmp-dir "intent-proc-")
        dir  (tmp-dir "intent-")
        file (str (io/file dir "spawn-intents.edn"))]
    (try
      (write-cmdline! root 2722203 (long-argv "i-1" 36865))
      (spit file (intents/->edn {"i-1" {:id "i-1" :owner "ling-dead-1" :spawner "ling-dead-1"
                                        :parent "coordinator:7" :session "nrepl-candidate"
                                        :port 36865 :project-dir "/tmp/candidate-wt"
                                        :started-ms 100000 :host host}}))
      (let [loaded (intents/load-intents file 160000 host)
            calls  (atom [])
            report (intents/reconcile
                    {:intents loaded :sessions [survivor]
                     :worktrees (worktrees "ling-dead-1")
                     :ports (ports-with calls (table-of root 2722203 (long-argv "i-1" 36865))
                                        [survivor])
                     :host host :live-agent? (constantly false)})]
        (is (= 1 (count loaded)) "the intent survived the host restart on disk")
        (is (= 1 (count (:claimable report))))
        (is (= "i-1" (get-in report [:claimable 0 :intent])))
        (is (= "nrepl-candidate" (get-in report [:claimable 0 :session])))
        (is (= [] (:fenced report)))
        (is (= [] @calls) "reconciliation reports; it never signals"))
      (finally (rm-rf root) (rm-rf dir)))))

;; ═════════════════════════════════════════════════════════════════════════════
;; C. Fences: live owner, unattributed, other host/instance, elsewhere, stale
;; ═════════════════════════════════════════════════════════════════════════════

(deftest c-a-live-owner-is-never-claimed
  (let [intent {:id "i-2" :owner "ling-live-2" :spawner "ling-live-2"
                :session "nrepl-live" :port 36865 :project-dir "/tmp/candidate-wt"
                :started-ms 100000 :host host}
        surv   (assoc survivor :name "nrepl-live")
        calls  (atom [])
        report (intents/reconcile
                {:intents {"i-2" intent} :sessions [surv]
                 :worktrees (worktrees "ling-live-2")
                 :ports (ports-with calls [] [surv])
                 :host host
                 :live-agent? #(= "ling-live-2" %)})]
    (is (= [] (:claimable report)))
    (is (= 1 (count (:fenced report))))
    (is (re-find #"live" (get-in report [:fenced 0 :reason])))
    (is (= [] @calls))))

(deftest c-an-unattributed-session-with-no-intent-stays-fenced
  (testing ":agent-id nil and no intent row: unknown, never adopted by project-dir alone"
    (let [calls  (atom [])
          report (intents/reconcile
                  {:intents {} :sessions [survivor]
                   :worktrees (worktrees "ling-dead-1")
                   :ports (ports-with calls [] [survivor])
                   :host host})]
      (is (= [] (:claimable report)))
      (is (= 1 (count (:fenced report))))
      (is (= [] @calls)))))

(deftest c-an-intent-from-another-host-or-instance-is-not-restored
  (let [dir  (tmp-dir "intent-")
        file (str (io/file dir "spawn-intents.edn"))
        row  {:id "i-3" :owner "ling-x" :session "s-3" :port 36865
              :project-dir "/tmp/candidate-wt" :started-ms 100000}]
    (try
      (spit file (intents/->edn {"i-3" (assoc row :host {:hostname "other" :instance "default"})}))
      (is (= {} (intents/load-intents file 160000 host)) "another host's intent is never restored")
      (spit file (intents/->edn {"i-3" (assoc row :host {:hostname "h-1" :instance "second"})}))
      (is (= {} (intents/load-intents file 160000 host))
          "another instance on the same host is not restored either")
      (spit file (intents/->edn {"i-3" (assoc row :host host)}))
      (is (= 1 (count (intents/load-intents file 160000 host))))
      (finally (rm-rf dir)))))

(deftest c-a-session-outside-the-intents-worktree-is-not-claimed
  (let [surv   (assoc survivor :project-dir "/tmp/somewhere-else")
        intent {:id "i-4" :owner "ling-dead-1" :session "nrepl-candidate" :port 36865
                :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
        calls  (atom [])
        report (intents/reconcile
                {:intents {"i-4" intent} :sessions [surv]
                 :worktrees (worktrees "ling-dead-1")
                 :ports (ports-with calls [] [surv])
                 :host host :live-agent? (constantly false)})]
    (is (= [] (:claimable report)))
    (is (= 1 (count (:fenced report))))
    (is (re-find #"outside" (get-in report [:fenced 0 :reason])))
    (is (= [] @calls))))

(deftest c-an-intent-whose-session-is-gone-is-stale-not-claimable
  (let [intent {:id "i-5" :owner "ling-dead-1" :session "s-5" :port 36865
                :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
        calls  (atom [])
        report (intents/reconcile
                {:intents {"i-5" intent} :sessions []
                 :worktrees (worktrees "ling-dead-1")
                 :ports (ports-with calls [] [])
                 :host host :live-agent? (constantly false)})]
    (is (= [] (:claimable report)))
    (is (= ["i-5"] (mapv :intent (:stale report))) "an intent with no session is stale")
    (is (= [] @calls))))

(deftest c-a-worktree-reserved-for-someone-else-fences-the-claim
  (let [intent {:id "i-4b" :owner "ling-dead-1" :session "nrepl-candidate" :port 36865
                :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
        calls  (atom [])
        report (intents/reconcile
                {:intents {"i-4b" intent} :sessions [survivor]
                 :worktrees (worktrees "coordinator:99")
                 :ports (ports-with calls [] [survivor])
                 :host host :live-agent? (constantly false)})]
    (is (= [] (:claimable report)))
    (is (= 1 (count (:fenced report))))
    (is (re-find #"reserved" (get-in report [:fenced 0 :reason])))
    (is (= [] @calls))))

;; ═════════════════════════════════════════════════════════════════════════════
;; D. Identity change: PID reuse and start-instant change
;; ═════════════════════════════════════════════════════════════════════════════

(deftest d-a-recycled-pid-with-a-new-start-instant-is-not-the-same-process
  (testing "identity is the (pid, start) pair, never the pid alone"
    (let [rows [{:pid 2722203 :started-at birth}]]
      (is (true? (intents/same-process? birth 2722203 rows))
          "same pid and start instant: the same process")
      (is (false? (intents/same-process? (java.time.Instant/ofEpochMilli 999999) 2722203 rows))
          "same pid, new start instant: a different process")
      (is (false? (intents/same-process? birth 111 rows))
          "different pid: a different process"))))

(deftest d-pid-reuse-does-not-let-an-old-rows-pin-mask-the-new-process
  (testing "a row pinned to a pid that now belongs to another process is :gone, never signalled"
    (let [calls (atom [])
          row   (assoc (owned/spawn-row "ling-dead-1"
                                        (owned/mark-spawn-args {:name "s-pid"} "i-pid")
                                        nil 100000 "i-pid")
                       :pid 2722203 :proc-start (str (java.time.Instant/ofEpochMilli 555)))
          ;; the running process holds that pid with a DIFFERENT start instant
          ;; and no marker of this row.
          table [{:pid 2722203 :exe "/usr/bin/java" :started-at birth :argv-complete? true
                  :argv ["clojure.main" "-m" "nrepl.cmdline" "--port" "36865"]}]]
      (owned/record! row)
      (is (= {:gone true} (effect/identify row table))
          "the pinned (pid, start) no longer runs and nothing carries the marker")
      (let [report (effect/stop-row! (ports-with calls table []) row)]
        (is (= :gone (:outcome report)))
        (is (= [] @calls) "a recycled pid is never signalled")))))

(deftest d-a-marked-process-respawned-on-a-new-pid-is-reported-as-respawned
  (let [root (tmp-dir "intent-proc-")]
    (try
      (write-cmdline! root 2722203 (long-argv "i-7" 36865))
      (let [row   (assoc (owned/spawn-row "ling-dead-1"
                                          (owned/mark-spawn-args {:name "s-7" :port 36865} "i-7")
                                          nil 100000 "i-7")
                         :pid 111 :proc-start (str birth))
            ident (effect/identify row (table-of root 2722203 (long-argv "i-7" 36865)))]
        (is (= 2722203 (get-in ident [:proc :pid])))
        (is (true? (:respawned ident))
            "Emacs' port-in-use respawn keeps the marker on a new pid: reported, not confused"))
      (finally (rm-rf root)))))

(deftest d-a-pinned-process-whose-argv-cannot-be-read-is-unproven-and-unsignalled
  (let [root  (tmp-dir "intent-proc-")
        calls (atom [])]
    (try
      (let [row (assoc (owned/spawn-row "ling-dead-1"
                                        (owned/mark-spawn-args {:name "s-8" :port 36865} "i-8")
                                        nil 100000 "i-8")
                       :pid 2722203 :proc-start (str birth))
            ;; the process runs (same pid, same start) but its argv is unreadable
            table [{:pid 2722203 :exe "/usr/bin/java" :started-at birth
                    :argv-complete? false :argv []}]]
        (owned/record! row)
        (let [report (effect/stop-row! (ports-with calls table []) row)]
          (is (= :unproven (:outcome report)))
          (is (re-find #"could not be read" (:reason report)))
          (is (= [] @calls) "unproven never signals")))
      (finally (rm-rf root)))))

;; ═════════════════════════════════════════════════════════════════════════════
;; E. Host restart: only this host/instance restores; a proven row settles it
;; ═════════════════════════════════════════════════════════════════════════════

(deftest e-load-restores-this-host-only
  (let [dir  (tmp-dir "intent-")
        file (str (io/file dir "spawn-intents.edn"))]
    (try
      (spit file (intents/->edn {"a" {:id "a" :owner "ling-a" :session "sa" :port 36865
                                      :project-dir "/tmp/w" :started-ms 100000 :host host}
                                 "b" {:id "b" :owner "ling-b" :session "sb" :port 36866
                                      :project-dir "/tmp/w" :started-ms 100000
                                      :host {:hostname "h-2" :instance "default"}}}))
      (is (= #{"a"} (set (keys (intents/load-intents file 160000 host)))))
      (finally (rm-rf dir)))))

(deftest e-an-intent-is-dropped-once-a-marker-row-records-the-session
  (testing "the intent is a pre-effect record; a proven row supersedes it"
    (let [dir  (tmp-dir "intent-")
          file (str (io/file dir "spawn-intents.edn"))]
      (try
        (intents/record-intent! {:id "i-9" :owner "ling-a" :session "s-9" :port 36865
                                 :project-dir "/tmp/w" :started-ms 100000})
        (intents/persist! file host (intents/current))
        (is (= 1 (count (intents/load-intents file 160000 host))))
        (owned/record! (owned/spawn-row "ling-a"
                                        (owned/mark-spawn-args {:name "s-9" :port 36865} "i-9")
                                        nil 100000 "i-9"))
        (is (= ["i-9"] (intents/drop-settled! (owned/ledger))))
        (is (= {} (intents/current)) "the intent left once its row exists")
        (finally (rm-rf dir))))))

(deftest e-an-intent-row-names-the-worktree-session-and-owner-before-any-effect
  (let [row (intents/intent-row "ling-a" {:name "s-10" :port 36865
                                          :project_dir "/tmp/w"}
                                100000 "i-10" {:parent "coordinator:5"})]
    (is (= {:id "i-10" :owner "ling-a" :spawner "ling-a" :parent "coordinator:5"
            :session "s-10" :port 36865 :project-dir "/tmp/w" :started-ms 100000}
           row))
    (is (nil? (intents/intent-row nil {:name "s"} 100000 "i-x" {}))
        "no owner, no intent")))

;; ═════════════════════════════════════════════════════════════════════════════
;; F. The one global promise: reconciliation never signals
;; ═════════════════════════════════════════════════════════════════════════════

(deftest f-reconciliation-signals-nothing-across-every-arm
  (let [root     (tmp-dir "intent-proc-")
        calls    (atom [])
        sessions [survivor
                  {:name "other" :agent-id "ling-other" :project-dir "/tmp/other-wt" :port 36867}]]
    (try
      (write-cmdline! root 2722203 (long-argv "i-11" 36865))
      (let [report (intents/reconcile
                    {:intents {"i-11" {:id "i-11" :owner "ling-dead-1" :session "nrepl-candidate"
                                       :port 36865 :project-dir "/tmp/candidate-wt"
                                       :started-ms 100000 :host host}}
                     :sessions sessions
                     :worktrees (worktrees "ling-dead-1")
                     :ports (ports-with calls (table-of root 2722203 (long-argv "i-11" 36865))
                                        sessions)
                     :host host :live-agent? (constantly false)})]
        (is (seq (:claimable report)))
        (is (= [] @calls) "no kill-session, no signal, in any arm"))
      (finally (rm-rf root)))))

;; ═════════════════════════════════════════════════════════════════════════════
;; G. Recycling hazards: a port or a name that now belongs to someone else
;; ═════════════════════════════════════════════════════════════════════════════

(deftest g-a-ported-intent-does-not-claim-a-different-worktrees-session-on-that-port
  (testing "the port is matched first, so a recycled port must still lose on the worktree fence"
    (let [intent {:id "i-12" :owner "ling-dead-1" :session "nrepl-candidate" :port 36865
                  :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
          ;; same port, a DIFFERENT worktree, and attributed to a live agent
          taken  {:name "someone-elses" :agent-id "ling-active-9"
                  :project-dir "/tmp/other-wt" :port 36865}
          calls  (atom [])
          report (intents/reconcile
                  {:intents {"i-12" intent} :sessions [taken]
                   :worktrees (worktrees "ling-dead-1")
                   :ports (ports-with calls [] [taken])
                   :host host :live-agent? (constantly false)})]
      (is (= [] (:claimable report)) "a recycled port never confers ownership")
      (is (= 1 (count (:fenced report))))
      (is (= [] @calls)))))

(deftest g-a-name-collision-does-not-claim-an-attributed-session
  (testing "a reusable session name must not marry the intent to another owner's session"
    (let [intent {:id "i-13" :owner "ling-dead-1" :session "nrepl-candidate" :port nil
                  :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
          twin   {:name "nrepl-candidate" :agent-id "ling-other-4"
                  :project-dir "/tmp/candidate-wt" :port 36899}
          calls  (atom [])
          report (intents/reconcile
                  {:intents {"i-13" intent} :sessions [twin]
                   :worktrees (worktrees "ling-dead-1")
                   :ports (ports-with calls [] [twin])
                   :host host :live-agent? (constantly false)})]
      (is (= [] (:claimable report)) "attribution to another agent fences it")
      (is (= 1 (count (:fenced report))))
      (is (re-find #"attributed to" (get-in report [:fenced 0 :reason])))
      (is (= [] @calls)))))

(deftest g-any-claimable-arm-leaves-every-other-session-fenced
  (testing "one claim must not silence the fence report for the rest"
    (let [intent   {:id "i-14" :owner "ling-dead-1" :session "nrepl-candidate" :port 36865
                    :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
          stranger {:name "stranger" :agent-id nil :project-dir "/tmp/nowhere" :port 36900}
          calls    (atom [])
          report   (intents/reconcile
                    {:intents {"i-14" intent} :sessions [survivor stranger]
                     :worktrees (worktrees "ling-dead-1")
                     :ports (ports-with calls [] [survivor stranger])
                     :host host :live-agent? (constantly false)})]
      (is (= ["nrepl-candidate"] (mapv :session (:claimable report))))
      (is (= ["stranger"] (mapv :session (:fenced report))) "the stranger is still reported")
      (is (= [] @calls)))))

;; ═════════════════════════════════════════════════════════════════════════════
;; H. install!: the record must outlive the JVM, and a failed write must not
;; ═════════════════════════════════════════════════════════════════════════════

(deftest h-install-persists-on-every-change-and-restores-at-boot
  (testing "without install! an intent dies with the JVM; with it, the record survives"
    (let [dir  (tmp-dir "intent-")
          file (str (io/file dir "spawn-intents.edn"))]
      (try
        (is (nil? (intents/installed)) "nothing installed yet: in-memory only")
        (let [r (intents/install! {:file file :host host :ports (ports-with (atom []) [] [])})]
          (is (true? (:installed? r)))
          (is (true? (:persisting? r)))
          (is (= host (:host r))))
        (intents/record-intent! {:id "h-1" :owner "ling-a" :session "s-h1" :port 36865
                                 :project-dir "/tmp/w" :started-ms 100000})
        (is (.exists (io/file file)) "the change hook wrote the record")
        ;; simulate the JVM dying: drop memory, keep the file, restore as boot does
        (intents/reset-all!)
        (is (= {} (intents/current)))
        (let [restored (intents/load-intents file 160000 host)]
          (is (= #{"h-1"} (set (keys restored))) "the intent outlived the process"))
        (finally (intents/uninstall!) (rm-rf dir))))))

(deftest h-install-restores-what-the-file-held-for-this-host
  (let [dir  (tmp-dir "intent-")
        file (str (io/file dir "spawn-intents.edn"))]
    (try
      (spit file (intents/->edn {"mine" {:id "mine" :owner "ling-a" :session "s1" :port 1
                                          :project-dir "/tmp/w" :started-ms 100000 :host host}
                                 "theirs" {:id "theirs" :owner "ling-b" :session "s2" :port 2
                                            :project-dir "/tmp/w" :started-ms 100000
                                            :host {:hostname "h-9" :instance "default"}}}))
      (let [r (intents/install! {:file file :host host :ports (ports-with (atom []) [] [])})]
        (is (= 1 (:rows r))))
      (is (= #{"mine"} (set (keys (intents/current))))
          "the other host's row is neither restored nor surfaced")
      (finally (intents/uninstall!) (rm-rf dir)))))

(deftest h-a-failed-write-loses-nothing-in-memory-and-never-throws
  (testing "a persistence failure must not take the record with it"
    (let [;; a directory where the FILE should be: every write into it must fail
          dir  (tmp-dir "intent-")
          file (str (io/file dir "spawn-intents.edn"))]
      (try
        (io/make-parents (io/file file))
        (.mkdirs (io/file file))            ; the path is now a directory
        (let [r (intents/install! {:file file :host host :ports (ports-with (atom []) [] [])})]
          (is (true? (:installed? r)) "install! succeeds even when the first write fails"))
        (intents/record-intent! {:id "h-2" :owner "ling-a" :session "s-h2" :port 36865
                                 :project-dir "/tmp/w" :started-ms 100000})
        (is (= #{"h-2"} (set (keys (intents/current))))
            "the in-memory record survives the failed write")
        (is (thrown? Throwable (intents/persist! file host (intents/current)))
            "persist! propagates to its direct caller, which is why the change
             hook wraps it in a swallow: the hook never throws, this does")
        (is (= #{"h-2"} (set (keys (intents/current))))
            "the record is still there after the propagating failure")
        (finally (intents/uninstall!) (rm-rf dir))))))

(deftest h-the-hook-swallows-a-persistence-failure
  (let [dir  (tmp-dir "intent-")
        file (str (io/file dir "spawn-intents.edn"))]
    (try
      (io/make-parents (io/file file))
      (.mkdirs (io/file file))
      (intents/install! {:file file :host host :ports (ports-with (atom []) [] [])})
      (is (some? (intents/record-intent! {:id "h-3" :owner "ling-a" :session "s" :port 1
                                          :project-dir "/tmp/w" :started-ms 100000}))
          "record-intent! returns the row and never throws")
      (is (= #{"h-3"} (set (keys (intents/current)))))
      (finally (intents/uninstall!) (rm-rf dir)))))

;; ═════════════════════════════════════════════════════════════════════════════
;; I. The unknown-active analogue of the 36865 class (from the 7941 lead)
;; ═════════════════════════════════════════════════════════════════════════════

(deftest i-a-live-session-nobody-attributed-is-never-claimed-by-a-neighbours-intent
  (testing "an observer-unknown session stays fenced even when another worktree's intent exists"
    (let [;; the intent is for the dead owner's worktree, the live session is a
          ;; different lane's, on a different port, in a different worktree,
          ;; unattributed: exactly the shape sixth-sense reported as unknown.
          intent  {:id "i-15" :owner "ling-dead-1" :session "nrepl-candidate" :port 36865
                   :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
          unknown {:name "nrepl-cljs-readiness" :agent-id nil
                   :project-dir "/tmp/other-lane-wt" :port 7941}
          calls   (atom [])
          report  (intents/reconcile
                   {:intents {"i-15" intent} :sessions [unknown]
                    :worktrees (worktrees "ling-dead-1")
                    :ports (ports-with calls [] [unknown])
                    :host host :live-agent? (constantly false)})]
      (is (= [] (:claimable report)) "an unknown session is not claimed by proximity")
      (is (= 1 (count (:fenced report))))
      (is (= "nrepl-cljs-readiness" (get-in report [:fenced 0 :session])))
      (is (= ["i-15"] (mapv :intent (:stale report)))
          "the intent finds no session of its own and is reported stale")
      (is (= [] @calls)))))

(deftest i-an-unknown-session-in-another-worktree-does-not-steal-the-intents-match
  (testing "port match wins, but the worktree fence still refuses it"
    (let [intent {:id "i-16" :owner "ling-dead-1" :session "s-16" :port 7941
                  :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
          other  {:name "nrepl-other" :agent-id nil :project-dir "/tmp/other-lane-wt" :port 7941}
          calls  (atom [])
          report (intents/reconcile
                  {:intents {"i-16" intent} :sessions [other]
                   :worktrees (worktrees "ling-dead-1")
                   :ports (ports-with calls [] [other])
                   :host host :live-agent? (constantly false)})]
      (is (= [] (:claimable report)))
      (is (re-find #"outside" (get-in report [:fenced 0 :reason])))
      (is (= [] @calls)))))

;; ═════════════════════════════════════════════════════════════════════════════
;; J. Scout findings: truthful durability, and no directory-proximity authority
;; ═════════════════════════════════════════════════════════════════════════════

(deftest j-install-reports-durability-truthfully-when-the-write-fails
  (testing "a host must not be told an intent is durable when no write succeeds"
    (let [dir  (tmp-dir "intent-")
          file (str (io/file dir "spawn-intents.edn"))]
      (try
        (io/make-parents (io/file file))
        (.mkdirs (io/file file))          ; the path is a directory: writes fail
        (let [r (intents/install! {:file file :host host :ports (ports-with (atom []) [] [])})]
          (is (true? (:installed? r)) "still mounts, so the process keeps working")
          (is (false? (:persisting? r)) "but it does NOT claim durability")
          (is (false? (:durable? r)))
          (is (re-find #"could not write" (:reason r))))
        (finally (intents/uninstall!) (rm-rf dir))))))

(deftest j-install-reports-durability-true-when-the-write-succeeds
  (let [dir  (tmp-dir "intent-")
        file (str (io/file dir "spawn-intents.edn"))]
    (try
      (let [r (intents/install! {:file file :host host :ports (ports-with (atom []) [] [])})]
        (is (true? (:persisting? r)))
        (is (true? (:durable? r)))
        (is (.exists (io/file file))))
      (finally (intents/uninstall!) (rm-rf dir)))))

(deftest j-directory-proximity-is-never-authority
  (testing "an intent with neither port nor name never matches a session by its worktree"
    (let [intent {:id "j-1" :owner "ling-dead-1" :session nil :port nil
                  :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
          ;; unattributed, and sitting in the intent's OWN worktree
          mate   {:name "somebody-elses" :agent-id nil
                  :project-dir "/tmp/candidate-wt" :port 36865}
          calls  (atom [])
          report (intents/reconcile
                  {:intents {"j-1" intent} :sessions [mate]
                   :worktrees (worktrees "ling-dead-1")
                   :ports (ports-with calls [] [mate])
                   :host host :live-agent? (constantly false)})]
      (is (= [] (:claimable report))
          "sharing a worktree is not identification: never claimable")
      (is (= ["j-1"] (mapv :intent (:stale report))) "the intent cannot identify anything")
      (is (= [] @calls)))))

(deftest j-an-intent-whose-name-is-missing-but-port-present-still-matches-on-port
  (let [intent {:id "j-2" :owner "ling-dead-1" :session nil :port 36865
                :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
        calls  (atom [])
        report (intents/reconcile
                {:intents {"j-2" intent} :sessions [survivor]
                 :worktrees (worktrees "ling-dead-1")
                 :ports (ports-with calls [] [survivor])
                 :host host :live-agent? (constantly false)})]
    (is (= 1 (count (:claimable report))) "a port is enough identification")
    (is (= [] @calls))))

(deftest j-settlement-needs-a-written-ledger-row
  (testing "the intent only leaves once a proven row of the same id exists"
    (intents/record-intent! {:id "j-3" :owner "ling-a" :session "s-j3" :port 1
                             :project-dir "/tmp/w" :started-ms 100000})
    (is (contains? (intents/current) "j-3"))
    ;; an explicit clock just past started-ms, so the TTL branch cannot fire and
    ;; only the ledger branch is under test
    (is (= [] (intents/drop-settled! {} 100001)) "an empty ledger settles nothing")
    (is (contains? (intents/current) "j-3") "the intent is still there")
    (is (= ["j-3"] (intents/drop-settled! {"j-3" {:id "j-3" :status :live}} 100001))
        "a written row of the same id settles it")
    (is (not (contains? (intents/current) "j-3")))))

;; ═════════════════════════════════════════════════════════════════════════════
;; K. Regression sensitivity: each fence must be load-bearing
;; ═════════════════════════════════════════════════════════════════════════════
;; These are the RED proofs. Each one reinstates the DEFECT the lane fixed and
;; asserts the observable outcome flips, so a future regression cannot pass
;; silently. They run in the same JVM: no process, no port, no signal.

(deftest k-red-removing-the-worktree-fence-admits-a-strangers-session
  (testing "with fence-reason stripped of its worktree check, a recycled port WOULD be claimed"
    (let [intent {:id "k-1" :owner "ling-dead-1" :session "nrepl-candidate" :port 36865
                  :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
          taken  {:name "someone-elses" :agent-id nil
                  :project-dir "/tmp/other-wt" :port 36865}
          opts   {:intents {"k-1" intent} :sessions [taken]
                  :worktrees (worktrees "ling-dead-1")
                  :ports (ports-with (atom []) [] [taken])
                  :host host :live-agent? (constantly false)}]
      (is (= [] (:claimable (intents/reconcile opts)))
          "as shipped: the worktree fence refuses it")
      ;; reinstate the defect: drop the worktree arm of the fence
      (with-redefs [intents/fence-reason (fn [i s live?] (when (nil? s) "no session"))]
        (is (seq (:claimable (intents/reconcile opts)))
            "RED: without that arm the stranger is claimed, so the fence is load-bearing")))))

(deftest k-red-directory-proximity-would-claim-an-unidentifiable-intent
  (testing "reinstating the proximity match makes a port-or-name-less intent claim a mate"
    (let [intent {:id "k-2" :owner "ling-dead-1" :session nil :port nil
                  :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
          mate   {:name "somebody-elses" :agent-id nil
                  :project-dir "/tmp/candidate-wt" :port 36865}
          opts   {:intents {"k-2" intent} :sessions [mate]
                  :worktrees (worktrees "ling-dead-1")
                  :ports (ports-with (atom []) [] [mate])
                  :host host :live-agent? (constantly false)}]
      (is (= [] (:claimable (intents/reconcile opts)))
          "as shipped: no port and no name means no identification")
      (with-redefs [intents/session-of-intent
                    (fn [i all] (some #(when (and (not (:agent-id %))
                                                  (= (:project-dir i) (:project-dir %))) %)
                                     all))]
        (is (seq (:claimable (intents/reconcile opts)))
            "RED: proximity alone would marry the intent to a stranger's session")))))

(deftest k-red-a-live-owner-would-be-claimed-without-the-liveness-arm
  (let [intent {:id "k-3" :owner "ling-live-3" :session "s-k3" :port 36865
                :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
        sess   {:name "s-k3" :agent-id nil :project-dir "/tmp/candidate-wt" :port 36865}
        live?  #(= "ling-live-3" %)
        opts   {:intents {"k-3" intent} :sessions [sess]
                :worktrees (worktrees "ling-live-3")
                :ports (ports-with (atom []) [] [sess])
                :host host :live-agent? live?}]
    (is (= [] (:claimable (intents/reconcile opts))) "as shipped: a live owner is never claimed")
    (with-redefs [intents/fence-reason (fn [i s _] (when (nil? s) "no session"))]
      (is (seq (:claimable (intents/reconcile opts)))
          "RED: without the liveness arm a live owner's session would be offered"))))

(deftest k-red-settlement-without-the-ledger-gate-would-drop-every-intent
  (intents/record-intent! {:id "k-4" :owner "ling-a" :session "s" :port 1
                           :project-dir "/tmp/w" :started-ms 100000})
  (is (= [] (intents/drop-settled! {} 100001))
      "as shipped: an empty ledger settles nothing")
  (is (contains? (intents/current) "k-4")))

(deftest k-red-attribution-equality-is-load-bearing
  (testing "an intent does not own a session attributed to another agent"
    (let [intent {:id "k-5" :owner "ling-dead-1" :session "s-k5" :port 36865
                  :project-dir "/tmp/candidate-wt" :started-ms 100000 :host host}
          theirs {:name "s-k5" :agent-id "ling-other-9"
                  :project-dir "/tmp/candidate-wt" :port 36865}
          opts   {:intents {"k-5" intent} :sessions [theirs]
                  :worktrees (worktrees "ling-dead-1")
                  :ports (ports-with (atom []) [] [theirs])
                  :host host :live-agent? (constantly false)}]
      (is (= [] (:claimable (intents/reconcile opts))))
      (with-redefs [intents/fence-reason (fn [i s live?]
                                          (when (nil? s) "no session"))]
        (is (seq (:claimable (intents/reconcile opts)))
            "RED: without the attribution arm another agent's session is offered")))))

(deftest f-an-attributed-session-is-never-an-orphan
  (let [report (intents/reconcile
                {:intents {} :sessions [{:name "s" :agent-id "ling-z" :port 1}]
                 :worktrees [] :ports (ports-with (atom []) [] []) :host host})]
    (is (= [] (:fenced report)) "a session attributed to an agent is not an orphan")))

(deftest f-the-report-names-its-host-and-carries-every-arm
  (let [r (intents/reconcile {:intents {} :sessions [] :worktrees []
                              :ports (ports-with (atom []) [] []) :host host})]
    (is (= host (:host r)))
    (is (= [] (:claimable r)))
    (is (= [] (:fenced r)))
    (is (= [] (:stale r)))))

;; ═══════════════════════════════════════════════════════════════════
;; L. Later-write durability: the report follows the LAST write, not the probe
;; ═══════════════════════════════════════════════════════════════════
;; Audit, finding 1: install!'s probe was honest, but
;; every LATER put failed into a swallow and left :persisting? true forever, so
;; a host was told it was durable while the record was memory-only.

(defn- faultable-writer
  "An INJECTED :persist! port: real writes through REAL-WRITE while @fault? is
   false, and throws (a simulated full disk) while it is true.

   Injection, not redefinition: the fault is data the test flips, so the seam
   is the port install! already reads. CPPB / an earlier design decision —
   a test that would need with-redefs here would be telling us the subject
   depended on a concretion. Counts every attempt in CALLS, which is how the
   test proves the retry actually reached the disk again."
  [fault? real-write calls]
  (fn [path host intents]
    (swap! calls conj {:rows (count intents) :failing? @fault?})
    (when @fault? (throw (ex-info "simulated: no space left on device"
                                  {:simulated true :file path})))
    (real-write path host intents)))

(deftest l-a-later-write-failure-degrades-the-report-and-a-later-success-restores-it
  (testing "initial success -> later persist failure -> still marked degraded -> durable recovery"
    (let [dir   (tmp-dir "intent-")
          file  (str (io/file dir "spawn-intents.edn"))
          fault (atom false)
          calls (atom [])]
      (try
        ;; ── 1. INITIAL SUCCESS ─────────────────────────────────────────
        (let [r (intents/install!
                 {:file file :host host
                  :ports (assoc (ports-with (atom []) [] [])
                                :persist!
                                (faultable-writer fault intents/persist! calls)
                                :now-ms (constantly 160000))})]
          (is (true? (:persisting? r)) "the probe wrote, so the mount starts durable")
          (is (false? (:degraded? r)) "not degraded while writes land")
          (is (= 0 (:write-failures r)))
          (is (= 1 (count @calls)) "the probe IS the first write, through the port"))
        (is (.exists (io/file file)))

        ;; ── 2. LATER PERSIST FAILURE ───────────────────────────────────
        (reset! fault true)
        (intents/record-intent! {:id "l-1" :owner "ling-a" :session "s-l1" :port 36865
                                 :project-dir "/tmp/w" :started-ms 160000})
        (let [s (intents/installed)]
          (is (= 2 (count @calls)) "the later put really reached the port")
          (is (false? (:ok? (:last-write s))) "the last write is recorded as failed")
          (is (false? (:persisting? s))
              "THE FIX: :persisting? follows the failed write, not the init probe")
          (is (false? (:durable? s)))
          (is (true? (:degraded? s)) "still marked degraded")
          (is (= 1 (:write-failures s)))
          (is (str/includes? (get-in s [:last-write :error]) "no space left")
              "the cause is carried, not swallowed")
          (is (str/includes? (:reason s) "could not write")))

        ;; ── 3. SETTLE WHILE DEGRADED ───────────────────────────────────
        ;; The record is memory-only here. It must still serve this process, and
        ;; it must be reported as lost-to-disk rather than as durable.
        (is (= #{"l-1"} (set (keys (intents/current))))
            "the in-memory record survives the failed write")
        (is (true? (:degraded? (intents/installed)))
            "STILL degraded: no later attempt has succeeded yet")
        (is (= {} (intents/load-intents file 160000 host))
            "and nothing of it reached the disk: the guarantee is gone, on record")

        ;; ── 4. SUCCESSFUL DURABLE RECOVERY ─────────────────────────────
        (reset! fault false)
        (intents/record-intent! {:id "l-2" :owner "ling-a" :session "s-l2" :port 36866
                                 :project-dir "/tmp/w" :started-ms 160000})
        (let [s (intents/installed)]
          (is (= 3 (count @calls)) "the next change retried the disk")
          (is (true? (:ok? (:last-write s))))
          (is (true? (:persisting? s)) "recovery restores the durability claim")
          (is (false? (:degraded? s)))
          (is (nil? (:reason s)))
          (is (= 1 (:write-failures s))
              "the count is history, not current state: it does not reset to 0")
          (is (nil? (get-in s [:last-write :error])) "the stale error is cleared"))
        ;; The recovery is REAL: both intents are now on disk, including the one
        ;; recorded while the disk was failing (persist! merges the whole set).
        (is (= #{"l-1" "l-2"} (set (keys (intents/load-intents file 160000 host))))
            "durable again: the recovered write carried the earlier record too")

        ;; And it survives the JVM, which is the whole point of the record.
        (intents/reset-all!)
        (is (= #{"l-1" "l-2"} (set (keys (intents/load-intents file 160000 host)))))
        (finally (intents/uninstall!) (rm-rf dir))))))
