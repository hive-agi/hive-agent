(ns hive-agent.sixth-sense.orphan-jvm-test
  "The orphan JVM watch against a STUB IProcessTable, stub CIDER sessions,
   a stub spawn source and a stub pulse, in front of a real sensorium. No
   thread; tests drive `tick!`. The /proc adapter is exercised on a fake
   /proc tree in a temp dir."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.git-progress :as git-progress]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-agent.sixth-sense.orphan-jvm :as oj]
            [hive-agent.sixth-sense.state :as state]))

(def nrepl-argv ["java" "-cp" "x.jar" "clojure.main" "-m" "nrepl.cmdline" "--port" "7933"
                 "--middleware" "[cider.nrepl/cider-middleware]"])
(def test-argv ["java" "-cp" "x.jar" "clojure.main" "-m" "cognitect.test-runner" "-e" "bench"])
(def mcp-argv ["java" "-cp" "x.jar" "clojure.main" "-m" "hive-mcp.server.core"])

(def hour 3600000)

(defn- proc [pid cwd argv & {:keys [started-ms rss-kb ppid] :or {started-ms 0 rss-kb 2097152 ppid 1}}]
  {:pid pid :ppid ppid :rss-kb rss-kb :cwd cwd :argv argv :started-ms started-ms})

;; =============================================================================
;; Pure
;; =============================================================================

(deftest kind-and-port-come-from-argv
  (is (= :nrepl (oj/jvm-kind nrepl-argv)))
  (is (= :test (oj/jvm-kind test-argv)))
  (is (nil? (oj/jvm-kind mcp-argv)) "hive-mcp is no candidate")
  (is (nil? (oj/jvm-kind ["java" "-m" "io.quarkus.bootstrap.runner.QuarkusEntryPoint"])))
  (is (= 7933 (oj/nrepl-port nrepl-argv)))
  (is (nil? (oj/nrepl-port test-argv)))
  (is (= {:kind :nrepl :port 7933} (select-keys (oj/candidate (proc 1 "/w" nrepl-argv)) [:kind :port])))
  (is (nil? (oj/candidate (proc 1 "/w" mcp-argv)))))

(deftest inside-matches-by-directory-not-prefix
  (is (oj/inside? "/w/a" "/w/a"))
  (is (oj/inside? "/w/a/" "/w/a/src"))
  (is (not (oj/inside? "/w/a" "/w/ab")))
  (is (not (oj/inside? nil "/w/a"))))

(def base-facts
  {:now (* 5 hour) :min-age-ms 600000 :exclude-pids #{} :live-agents #{}
   :spawns [] :sessions [] :owners {}})

(defn- jvm [pid wt & opts]
  (assoc (oj/candidate (apply proc pid wt nrepl-argv opts)) :worktree wt))

(deftest the-verdict-ladder
  (testing "nothing alive in the worktree: orphan, whatever its ppid"
    (is (= :orphan (oj/verdict (jvm 10 "/w/a" :ppid 1) base-facts)))
    (is (= :orphan (oj/verdict (jvm 10 "/w/a" :ppid 4242) base-facts))))
  (testing "the live hive-mcp JVM and excluded pids are never judged"
    (is (= :hive-mcp (oj/verdict (jvm 10 "/w/a") (assoc base-facts :exclude-pids #{10}))))
    (is (= :hive-mcp (oj/verdict (assoc (jvm 10 "/w/a") :argv (conj nrepl-argv "hive-mcp.server.core"))
                                 base-facts))))
  (testing "a young JVM is not judged yet"
    (is (= :young (oj/verdict (jvm 10 "/w/a" :started-ms (- (* 5 hour) 1000)) base-facts))))
  (testing "an unreadable cwd is no evidence"
    (is (= :no-cwd (oj/verdict (assoc (jvm 10 "/w/a") :worktree nil) base-facts))))
  (testing "a live ling working in the worktree keeps it"
    (let [f (assoc base-facts :spawns [{:agent "ling-a" :cwd "/w/a/sub"}] :live-agents #{"ling-a"})]
      (is (= :live-ling (oj/verdict (jvm 10 "/w/a") f))))
    (is (= :orphan (oj/verdict (jvm 10 "/w/a")
                               (assoc base-facts :spawns [{:agent "ling-a" :cwd "/w/a"}])))
        "a registered ling the pulse does not show alive keeps nothing"))
  (testing "a cider session owned by a live agent or a coordinator keeps it"
    (let [s {:port 7933 :agent-id "cc-x" :project-dir "/elsewhere/"}]
      (is (= :cider-owned (oj/verdict (jvm 10 "/w/a") (assoc base-facts :sessions [s] :live-agents #{"cc-x"}))))
      (is (= :orphan (oj/verdict (jvm 10 "/w/a") (assoc base-facts :sessions [s])))
          "a dead owner's session keeps nothing"))
    (is (= :cider-owned (oj/verdict (jvm 10 "/w/a")
                                    (assoc base-facts :sessions [{:port 1 :agent-id "coordinator:ab" :project-dir "/w/a/"}])))
        "matched by project dir, owned by a coordinator"))
  (testing "a worktree named after a live ling keeps it, though the ling's registered cwd is elsewhere"
    ;; an earlier bug report: ~/PP/hive-wt/<ling-id> held a live ling's nREPL.
    (let [f (assoc base-facts :live-agents #{"fx2-emacs-liveness"}
                   :spawns [{:agent "fx2-emacs-liveness" :cwd "/home/k/PP/hive/hive-emacs"}])]
      (is (= :live-ling (oj/verdict (jvm 10 "/home/k/PP/hive-wt/fx2-emacs-liveness") f)))
      (is (= :live-ling (oj/verdict (jvm 10 "/home/k/PP/hive-wt/fx2-emacs-liveness/") f)))
      (is (= :orphan (oj/verdict (jvm 10 "/home/k/PP/hive-wt/fx2-emacs-liveness")
                                 (assoc f :live-agents #{}))))
      (is (= :orphan (oj/verdict (jvm 10 "/home/k/PP/hive-wt/other") f))))
    (is (= "ling-z" (oj/owner-guess (jvm 10 "/w/ling-z") {:live-agents #{"ling-z"}}))))
  (testing "the recorded hive-git owner"
    (is (= :owner-live (oj/verdict (jvm 10 "/w/a") (assoc base-facts :owners {"/w/a" "ling-o"} :live-agents #{"ling-o"}))))
    (is (= :coordinator-claim (oj/verdict (jvm 10 "/w/a") (assoc base-facts :owners {"/w/a" "coordinator:6fe2d4c2"}))))
    (is (= :orphan (oj/verdict (jvm 10 "/w/a") (assoc base-facts :owners {"/w/a" "ling-dead"}))))))

(deftest owner-guess-prefers-the-session-then-the-record-then-the-latest-ling
  (let [j (jvm 10 "/w/a")]
    (is (= "cc-s" (oj/owner-guess j {:sessions [{:port 7933 :agent-id "cc-s"}] :owners {"/w/a" "o"}})))
    (is (= "o" (oj/owner-guess j {:owners {"/w/a" "o"}
                                  :spawns [{:agent "l" :cwd "/w/a"}]})))
    (is (= "l2" (oj/owner-guess j {:spawns [{:agent "l1" :cwd "/w/a" :spawned-at 1}
                                            {:agent "l2" :cwd "/w/a" :spawned-at 2}
                                            {:agent "far" :cwd "/w/b" :spawned-at 3}]})))
    (is (nil? (oj/owner-guess j {})))))

(deftest the-shout-carries-pid-rss-cwd-and-owner-guess
  (let [o (assoc (jvm 4242 "/w/a" :rss-kb 2572288) :cwd "/w/a" :owner-guess nil)
        s (oj/orphan-shout o 99)]
    (is (= "host" (:agent-id s)))
    (is (= :orphan-jvm (:event-type s)))
    (is (= "orphan-jvm nrepl pid 4242 (2512 MB) in /w/a, owner-guess unknown, port 7933" (:message s)))
    (is (= {:pid 4242 :rss-mb 2512 :cwd "/w/a" :worktree "/w/a" :owner-guess "unknown" :kind :nrepl :port 7933}
           (get-in s [:data :orphan-jvm])))))

(deftest proc-text-parsers
  (let [tcp (str "  sl  local_address rem_address   st tx_queue rx_queue tr tm->when retrnsmt   uid  timeout inode\n"
                 "   0: 0100007F:1EE6 00000000:0000 0A 00000000:00000000 00:00000000 00000000  1000        0 555 1 0\n"
                 "   1: 0100007F:1EE6 0100007F:9C40 01 00000000:00000000 00:00000000 00000000  1000        0 556 1 0\n"
                 "   2: 0100007F:1EED 00000000:0000 0A 00000000:00000000 00:00000000 00000000  1000        0 557 1 0\n")]
    (is (= {7910 #{"555"}} (oj/parse-listeners tcp #{7910})) "only LISTEN rows on the asked ports")
    (is (= {} (oj/parse-listeners nil #{7910}))))
  (is (= 946922 (oj/parse-start-ticks "2510698 (java) S 25762 2510698 25762 0 -1 4194560 1 2 3 4 5 6 7 8 20 0 99 0 946922 1 2")))
  (is (= 1795365339 (oj/parse-btime "cpu 1 2\nbtime 1795365339\nprocesses 9\n"))))

;; =============================================================================
;; Boundary: the source over stubs
;; =============================================================================

(defrecord StubTable [procs* listeners parents]
  oj/IProcessTable
  (processes [_] @procs*)
  (listener-pids [_ _ports] listeners)
  (parent-map [_] parents))

(defrecord StubCardBranches [rows calls*]
  oj/ICardBranches
  (card-branches [_ ids] (swap! calls* conj (vec (sort ids))) rows))

(defrecord StubSessions [rows]
  oj/ICiderSessions
  (sessions [_] rows))

(defrecord StubSpawns [rows]
  liveness/ISpawnSource
  (spawns [_] rows))

(defrecord StubLister [rows calls*]
  git-progress/IWorktreeLister
  (list-worktrees [_ _] (swap! calls* inc) rows))

(defn- rig [{:keys [procs live sessions spawns owners branches parents card-branches clock]}]
  (let [recorded (atom [])
        procs*   (atom procs)
        live*    (atom (or live #{}))
        calls*   (atom 0)
        cb-calls* (atom [])
        cb*      (atom (or card-branches {}))
        s        (state/->sensorium {:clock (constantly 77) :project-fn (constantly nil)})
        src      (oj/orphan-jvm-source
                  {:table          (->StubTable procs* #{18200} parents)
                   :cider          (->StubSessions (or sessions []))
                   :spawn-source   (->StubSpawns (or spawns []))
                   :live-agents-fn #(deref live*)
                   :lister         (->StubLister (into (mapv (fn [[p o]] {:worktree/path p :worktree/owner o}) owners)
                                                   (mapv (fn [[p b]] {:worktree/path p :worktree/branch b}) branches))
                                                  calls*)
                   :card-branches  (->StubCardBranches @cb* cb-calls*)
                   :root-fn        identity
                   :clock          (or clock (constantly (* 5 hour)))
                   :interval-ms    nil
                   :min-age-ms     600000})]
    (collect/attach! src (fn [shout] (swap! recorded conj shout) (state/sense! s shout)))
    (reset! (:attached-at* src) 0)
    {:src src :recorded recorded :s s :procs* procs* :live* live* :calls* calls* :cb-calls* cb-calls*}))

(def fleet
  [(proc 18113 "/home/k/PP/hive/hive-mcp" mcp-argv :ppid 18097)
   (proc 18200 "/w/mcp-nrepl" nrepl-argv)                     ; listens on 7910 per the stub
   (proc 101 "/w/busy" nrepl-argv)                            ; a live ling works here
   (proc 102 "/w/cider" (assoc nrepl-argv 7 "7923"))          ; owned cider session
   (proc 103 "/w/coord" test-argv)                            ; claimed by a coordinator
   (proc 104 "/w/dead" test-argv :rss-kb 3532636)             ; nobody: orphan
   (proc 105 "/w/young" nrepl-argv :started-ms (- (* 5 hour) 1000))
   (proc 106 nil nrepl-argv)                                  ; unreadable cwd
   (proc 107 "/w/other" ["java" "-jar" "keycloak.jar"])])

(def fleet-facts
  {:procs    fleet
   :live     #{"ling-busy" "cc-cider"}
   :spawns   [{:agent "ling-busy" :cwd "/w/busy"} {:agent "ling-gone" :cwd "/w/dead" :spawned-at 5}]
   :sessions [{:port 7923 :agent-id "cc-cider" :project-dir "/w/cider/"}]
   :owners   {"/w/coord" "coordinator:6fe2d4c2"}})

(deftest only-the-unused-jvm-is-reported-once
  (let [{:keys [src recorded s calls*]} (rig fleet-facts)]
    (is (= :orphan-jvm (collect/source-name src)))
    (is (collect/source-attached? src))
    (let [shouts (oj/tick! src)]
      (is (= [104] (mapv #(get-in % [:data :orphan-jvm :pid]) shouts))
          "hive-mcp, its 7910 listener, the busy, cider-owned, coordinator-claimed, young and cwd-less JVMs are kept")
      (is (= {:pid 104 :rss-mb 3450 :cwd "/w/dead" :worktree "/w/dead" :owner-guess "ling-gone" :kind :test}
             (get-in (first shouts) [:data :orphan-jvm]))))
    (is (= 1 @calls*) "owners listed because an orphan was left")
    (is (= [] (oj/tick! src)) "an orphan stays reported, not repeated")
    (is (= 1 @calls*) "owners cached")
    (is (= [] (:senses (state/drain s nil (core/->receptor {:parent "coordinator:x"}) nil)))
        "opt-in: a parent-scoped drain naming no class does not hear it")
    (let [drained (:senses (state/drain s nil (core/->receptor {:parent "coordinator:x" :classes ["orphan-jvm"]}) nil))]
      (is (= 1 (count drained)) "host-wide: a parent-scoped drain that names the class hears it")
      (is (= :sense/orphan-jvm (:sense/class (first drained))))
      (is (= {"pid" 104 "rss-mb" 3450 "cwd" "/w/dead" "worktree" "/w/dead"
              "owner-guess" "ling-gone" "kind" "test"}
             (get-in (core/sense->wire (first drained)) ["detail" "orphan-jvm"]))))
    (is (= 1 (count @recorded)))
    (collect/detach! src)
    (is (not (collect/source-attached? src)))))

(deftest a-recovered-jvm-that-orphans-again-is-reported-again
  (let [{:keys [src live*]} (rig fleet-facts)]
    (is (= 1 (count (oj/tick! src))))
    (swap! live* conj "ling-gone")
    (is (= [] (oj/tick! src)) "its registered ling is live again: kept, and forgotten as reported")
    (swap! live* disj "ling-gone")
    (is (= [104] (mapv #(get-in % [:data :orphan-jvm :pid]) (oj/tick! src))))))

(deftest nothing-is-judged-during-the-warm-up-or-without-a-table
  (let [{:keys [src]} (rig fleet-facts)]
    (reset! (:attached-at* src) (- (* 5 hour) 1000))
    (is (= [] (oj/tick! src)) "an empty pulse right after attach is not evidence"))
  (let [{:keys [src procs*]} (rig fleet-facts)]
    (reset! procs* nil)
    (is (= [] (oj/tick! src)) "an unreadable process table changes nothing")))

(deftest config-defaults
  (is (= {:enabled? true :interval-ms 60000 :min-age-ms 600000 :exclude-ports #{7910}} (oj/read-config nil)))
  (is (= {:enabled? false :interval-ms 5000 :min-age-ms 1000 :exclude-ports #{7910 7911}}
         (oj/read-config {:enabled? false :interval-ms "5000" :min-age-ms 1000 :exclude-ports [7910 7911]})))
  (is (= [] (oj/configured-sources (oj/read-config {:enabled? false}))))
  (is (= [:orphan-jvm] (mapv collect/source-name (oj/configured-sources (oj/read-config {:interval-ms 1}))))))

;; =============================================================================
;; The /proc adapter over a fake tree
;; =============================================================================

(defn- spit-in [dir rel text] (let [f (io/file dir rel)] (io/make-parents f) (spit f text)))

(deftest proc-table-reads-a-fake-proc
  (let [root (.toFile (java.nio.file.Files/createTempDirectory "fakeproc" (make-array java.nio.file.attribute.FileAttribute 0)))
        sym  (fn [link target] (java.nio.file.Files/createSymbolicLink
                                (.toPath (io/file root link)) (.toPath (io/file target))
                                (make-array java.nio.file.attribute.FileAttribute 0)))]
    (spit-in root "stat" "cpu 1\nbtime 1000\n")
    (spit-in root "net/tcp" (str "header\n"
                                 "   0: 0100007F:1EE6 00000000:0000 0A 00000000:00000000 00:00000000 00000000  1000        0 555 1 0\n"))
    (spit-in root "4242/comm" "java\n")
    (spit-in root "4242/status" "Name:\tjava\nPPid:\t1\nVmRSS:\t  2048 kB\n")
    (spit-in root "4242/stat" "4242 (java) S 1 1 1 0 -1 0 0 0 0 0 0 0 0 0 20 0 9 0 500 1 2")
    (spit-in root "4242/cmdline" (apply str (interpose "\u0000" nrepl-argv)))
    (sym "4242/cwd" "/tmp")
    (io/make-parents (io/file root "4242/fd/x"))
    (sym "4242/fd/7" "socket:[555]")
    (spit-in root "4243/comm" "bash\n")
    (let [t  (oj/proc-table (.getPath root))
          ps (oj/processes t)]
      (is (= [{:pid 4242 :ppid 1 :rss-kb 2048 :cwd "/tmp" :argv nrepl-argv :started-ms 1005000}] ps)
          "only java processes; start = btime + ticks/100")
      (is (= #{4242} (oj/listener-pids t #{7910})))
      (is (= #{} (oj/listener-pids t #{7911})))
      (is (= {4242 1} (oj/parent-map t)) "the ancestry of every pid the fake tree holds"))))

;; =============================================================================
;; Attribution
;; =============================================================================

(deftest ancestor-pids-walks-the-chain-and-stops-on-a-cycle
  (is (= [20 10 5 1] (oj/ancestor-pids {:pid 30} {30 20 20 10 10 5 5 1 1 0}))
      "nearest first, up to init")
  (is (= [20 10] (oj/ancestor-pids {:pid 30} {30 20 20 10 10 20})) "a cycle stops, never loops")
  (is (= [] (oj/ancestor-pids {:pid 30} nil)) "an unreadable table is no ancestry")
  (is (= [] (oj/ancestor-pids {:pid 30} {}))))

(deftest a-test-jvm-under-a-live-lings-own-process-is-that-lings
  ;; an earlier bug report: the ling registers the repo root as its
  ;; cwd and runs its test JVM from .worktrees/<lane>, so the pulse cwd match
  ;; misses it, yet the JVM descends from the ling's own pid.
  (let [j (assoc (jvm 400 "/repo/.worktrees/lane-a" :ppid 300) :kind :test)
        f {:now (* 5 hour) :min-age-ms 600000 :exclude-pids #{} :live-agents #{"ling-a"}
           :spawns [{:agent "ling-a" :cwd "/repo" :pid 100 :kanban-task-id "card-1"}]
           :sessions [] :owners {}
           :procs {400 300 300 200 200 100 100 1 1 0}}]
    (is (= :ling-ancestor (oj/verdict j f)))
    (is (= "ling-a" (oj/owner-guess j f)) "and the guess names the ling, not unknown")
    (testing "a ling the pulse does not show alive keeps nothing"
      (is (= :orphan (oj/verdict j (assoc f :live-agents #{})))))
    (testing "an unrelated ling's pid on no chain keeps nothing"
      (is (= :orphan (oj/verdict j (assoc f :live-agents #{"ling-b"}
                                             :spawns [{:agent "ling-b" :cwd "/repo" :pid 999}])))))
    (testing "ancestry outranks the recorded owner and the card branch"
      (is (= :ling-ancestor (oj/verdict j (assoc f :owners {"/repo/.worktrees/lane-a" "ling-o"}
                                                   :live-agents #{"ling-a" "ling-o"}
                                                   :card-branches {"card-1" #{"lane-a"}}
                                                   :wt-branches {"/repo/.worktrees/lane-a" "lane-a"})))))))

(deftest a-worktree-branch-on-a-live-lings-card-is-that-lings
  (let [j (jvm 400 "/repo/.worktrees/lane-a" :ppid 1)
        f {:now (* 5 hour) :min-age-ms 600000 :exclude-pids #{} :live-agents #{"ling-a"}
           :spawns [{:agent "ling-a" :cwd "/repo" :kanban-task-id "card-1"}]
           :sessions [] :owners {}
           :wt-branches {"/repo/.worktrees/lane-a" "fr1217-lane-a"}
           :card-branches {"card-1" #{"fr1217-lane-a" "other"}}}]
    (is (= :card-branch (oj/verdict j f)))
    (is (= "ling-a" (oj/owner-guess j f)))
    (testing "a branch the card does not name keeps nothing"
      (is (= :orphan (oj/verdict j (assoc f :card-branches {"card-1" #{"elsewhere"}})))))
    (testing "a card whose ling is not live keeps nothing"
      (is (= :orphan (oj/verdict j (assoc f :live-agents #{})))))
    (testing "the recorded owner still outranks the card branch"
      (is (= :owner-live (oj/verdict j (assoc f :owners {"/repo/.worktrees/lane-a" "ling-o"}
                                               :live-agents #{"ling-a" "ling-o"})))))
    (testing "the pulse cwd is consulted only after the card branch"
      (is (= :card-branch (oj/verdict j (assoc f
                                               :spawns (conj (:spawns f)
                                                             {:agent "ling-c" :cwd "/repo/.worktrees/lane-a"
                                                              :kanban-task-id "card-2"})
                                               :live-agents #{"ling-a" "ling-c"})))
          "a card-branch claim wins over a cwd match"))))

(deftest tick-attributes-a-live-lings-test-jvm-by-ancestry-and-card-branch
  (testing "ancestry: the ling runs tests from its worktree, registered at the repo root"
    (let [r (rig {:procs    [(proc 18113 "/home/k/PP/hive/hive-mcp" mcp-argv :ppid 18097)
                             (proc 400 "/repo/.worktrees/lane-a" test-argv :ppid 300)
                             (proc 104 "/repo/.worktrees/lane-dead" test-argv :rss-kb 3532636)]
                  :live     #{"ling-a"}
                  :spawns   [{:agent "ling-a" :cwd "/repo" :pid 100 :kanban-task-id "card-1"}
                             {:agent "ling-gone" :cwd "/repo/.worktrees/lane-dead" :spawned-at 5}]
                  :owners   {}
                  :branches []
                  :parents  {400 300 300 200 200 100 100 1 1 0 104 1}
                  :card-branches {}})]
      (is (= [104] (mapv #(get-in % [:data :orphan-jvm :pid]) (oj/tick! (:src r))))
          "the ling's own test JVM is kept by its ancestor chain, the dead lane's is reported")))
  (testing "card branch: no pid recorded, the worktree branch is on the live ling's card"
    (let [r (rig {:procs    [(proc 18113 "/home/k/PP/hive/hive-mcp" mcp-argv :ppid 18097)
                             (proc 401 "/repo/.worktrees/lane-b" test-argv :ppid 1)
                             (proc 104 "/repo/.worktrees/lane-dead" test-argv :rss-kb 3532636)]
                  :live     #{"ling-b"}
                  :spawns   [{:agent "ling-b" :cwd "/repo" :kanban-task-id "card-b"}
                             {:agent "ling-gone" :cwd "/repo/.worktrees/lane-dead" :spawned-at 5}]
                  :owners   {}
                  :branches [["/repo/.worktrees/lane-b" "fr1217-lane-b"]]
                  :parents  {401 1 104 1}
                  :card-branches {"card-b" #{"fr1217-lane-b"}}})]
      (is (= [104] (mapv #(get-in % [:data :orphan-jvm :pid]) (oj/tick! (:src r)))))
      (is (= [["card-b"]] @(:cb-calls* r))
          "card branches asked once, naming only the live ling's card")))
  (testing "card branches are not read when nothing is left orphaned"
    (let [r (rig {:procs    [(proc 18113 "/home/k/PP/hive/hive-mcp" mcp-argv :ppid 18097)
                             (proc 101 "/w/busy" nrepl-argv :ppid 1)]
                  :live     #{"ling-busy"}
                  :spawns   [{:agent "ling-busy" :cwd "/w/busy"}]
                  :owners   {}
                  :branches []
                  :parents  {101 1}
                  :card-branches {}})]
      (is (= [] (oj/tick! (:src r))))
      (is (= [] @(:cb-calls* r))))))
