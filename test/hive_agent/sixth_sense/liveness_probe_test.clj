(ns hive-agent.sixth-sense.liveness-probe-test
  "The liveness watch probes only recorded pids (and their children) and
   re-reads the registry only when it reports a change. Stub ports: a
   process table that COUNTS the environ files it is asked for, a spawn
   source counting its reads, a recording change feed."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-agent.sixth-sense.liveness-probe :as probe]
            [hive-agent.sixth-sense.liveness-rig :refer [rig spawn! spawn-pid! advance! senses
                                                         ->StubChanges ->StubSpawns]]))

;; A process table of `procs` {pid {:children [..] :environ ".."}} that
;; records every environ it is asked to read.
(defrecord StubProc [procs reads*]
  probe/IProcSource
  (children [_ pid] (get-in procs [pid :children] []))
  (environ [_ pid] (swap! reads* conj pid) (get-in procs [pid :environ])))

(defn- env [agent] (str "PATH=/bin\u0000" probe/slave-id-env "=" agent "\u0000"))

(def ^:private host-table
  "Like the measured host (663 processes): 663 unrelated ones, each carrying
   some ling's id, and two recorded ling pids, one with descendants."
  (merge (into {} (map (fn [p] [p {:environ (env (str "stranger-" p))}])) (range 1000 1663))
         {10 {:children [11 12] :environ "PATH=/bin"}
          11 {:children [13] :environ "TERM=x"}
          12 {:environ "HOME=/h"}
          13 {:environ (env "vt-1")}
          20 {:environ (env "other")}}))

(deftest the-gate-env-scan-reads-only-recorded-pids-and-their-children
  (let [reads* (atom [])
        ev     (probe/proc-environ-evidence (->StubProc host-table reads*))]
    (is (= #{"vt-1"} (probe/claimed ev #{"vt-1" "vt-2"} [10 20])))
    (is (= #{10 11 12 13 20} (set @reads*)) "five environ files, not 663")
    (is (= 5 (count @reads*)) "each read once")
    (reset! reads*  [])
    (is (= #{} (probe/claimed ev #{"vt-1"} [])) "no recorded pid, nothing to read")
    (is (= #{} (probe/claimed ev #{} [10])) "nobody pending, nothing to read")
    (is (empty? @reads*))))

(deftest the-gate-a-tick-reads-no-environ-for-a-ling-proven-by-its-pid
  (let [reads* (atom [])
        r      (rig)
        src    (assoc (:src r) :evidence (probe/proc-environ-evidence (->StubProc host-table reads*)))]
    (spawn-pid! r "h1" 2000 10)
    (reset! (:live-pids* r) #{10})
    (liveness/tick! src)
    (is (empty? @reads*) "the only pending ling recorded a pid: no environ read")
    (spawn! r "vt-1" 2000)
    (liveness/tick! src)
    (is (= #{10 11 12 13} (set @reads*)) "a pid-less ling: only the recorded tree is read")
    (reset! reads* [])
    (advance! r 200000)
    (liveness/tick! src)
    (is (empty? @reads*) "proven alive: never read again")
    (is (empty? (senses r)))))

(deftest a-cyclic-or-huge-process-tree-is-bounded
  (let [cyclic {1 {:children [2]} 2 {:children [1 3]} 3 {}}]
    (is (= [1 2 3] (probe/process-tree (->StubProc cyclic (atom [])) [1] 100))))
  (let [fan {1 {:children (range 2 10000)}}]
    (is (= probe/max-walk (count (probe/process-tree (->StubProc fan (atom [])) [1] probe/max-walk))))))

(deftest proc-fs-reads-children-and-environ-from-a-proc-tree
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "ss-proc" (make-array java.nio.file.attribute.FileAttribute 0)))
        put! (fn [path text] (let [f (java.io.File. root ^String path)]
                               (.mkdirs (.getParentFile f)) (spit f text)))]
    (try
      (put! "101/task/101/children" "102 103 ")
      (put! "101/task/104/children" "105")
      (put! "101/environ" "PATH=/bin")
      (put! "103/environ" (env "he-a"))
      (put! "105/environ" (env "he-b"))
      (put! "999/environ" (env "he-z"))
      (let [proc (probe/proc-fs (str root))]
        (is (= #{102 103 105} (set (probe/children proc 101))))
        (is (= [] (probe/children proc 555)) "unknown pid")
        (is (= #{"he-a" "he-b"} (probe/claimed (probe/proc-environ-evidence (str root))
                                               #{"he-a" "he-b" "he-z"} [101]))
            "he-z runs outside the recorded tree and is never read"))
      (finally (doseq [f (reverse (file-seq root))] (.delete ^java.io.File f))))))

(deftest environ-claim-reads-the-slave-id
  (is (= "he-x" (probe/environ-claim "PATH=/bin\u0000CLAUDE_SWARM_SLAVE_ID=he-x\u0000TERM=xterm\u0000")))
  (is (nil? (probe/environ-claim "CLAUDE_SWARM_SLAVE_ID=\u0000PATH=/bin")) "blank is no claim")
  (is (nil? (probe/environ-claim "XCLAUDE_SWARM_SLAVE_ID=he-x")) "prefix must anchor")
  (is (nil? (probe/environ-claim nil))))

(defspec environ-claim-finds-any-id-among-any-vars 100
  (prop/for-all [id     (gen/such-that #(not (str/blank? %)) gen/string-alphanumeric)
                 before (gen/vector (gen/fmap #(str "V" % "=x") gen/string-alphanumeric))
                 after  (gen/vector (gen/fmap #(str "W" % "=y") gen/string-alphanumeric))]
    (= id (probe/environ-claim
           (str/join "\u0000" (concat before [(str "CLAUDE_SWARM_SLAVE_ID=" id)] after))))))

(deftest pid-alive-knows-this-jvm-and-rejects-junk
  (is (true? (probe/pid-alive? (.pid (java.lang.ProcessHandle/current)))))
  (is (false? (probe/pid-alive? nil)))
  (is (false? (probe/pid-alive? "x")))
  (is (false? (probe/pid-alive? -3))))

;; -----------------------------------------------------------------------------
;; Recorded pids
;; -----------------------------------------------------------------------------

(deftest a-recorded-pid-is-probed-and-the-env-scan-skips-it
  (let [r (rig)]
    (spawn-pid! r "h1" 2000 77)
    (spawn! r "v1" 2000)
    (reset! (:live-pids* r) #{77})
    (liveness/tick! (:src r))
    (is (= [77] @(:pid-probes* r)))
    (is (= [#{"v1"}] @(:probes* r)) "the env scan asks only about the ling with no pid")
    (advance! r 200000)
    (liveness/tick! (:src r))
    (is (= ["v1"] (map :sense/agent (senses r))))))

(deftest a-dead-recorded-pid-is-no-life
  (let [r (rig)]
    (spawn-pid! r "h1" 2000 77)
    (liveness/tick! (:src r))
    (advance! r 100000)
    (is (= ["h1"] (map :agent-id (liveness/tick! (:src r)))))))

(deftest a-recorded-pid-is-probed-only-while-the-watch-is-pending
  (let [r (rig {:start 10000 :initial [{:agent "old" :spawned-at 500 :pid 1}]})]
    (liveness/tick! (:src r))
    (is (empty? @(:pid-probes* r)) "present at start: alive, never probed")
    (spawn-pid! r "loud" 11000 2)
    ((:fanout! r) {:agent-id "loud" :event-type :started})
    (spawn-pid! r "new" 11000 3)
    (liveness/tick! (:src r))
    (is (= [3] @(:pid-probes* r)) "a ling heard from is not probed")
    (reset! (:live-pids* r) #{3})
    (liveness/tick! (:src r))
    (liveness/tick! (:src r))
    (is (= [3 3] @(:pid-probes* r)) "once proven alive, never probed again")
    (is (empty? @(:probes* r)) "every pending ling had a pid: no env scan")))

(deftest a-reported-or-orphaned-watch-is-not-probed
  (let [r (rig)]
    (spawn-pid! r "h1" 2000 77)
    (swap! (:spawns* r) conj {:agent "orphan" :parent nil :spawned-at 2000 :pid 78})
    (liveness/tick! (:src r))
    (advance! r 100000)
    (liveness/tick! (:src r))
    (reset! (:pid-probes* r) [])
    (advance! r 100000)
    (liveness/tick! (:src r))
    (is (empty? @(:pid-probes* r)))))

(deftest a-throwing-pid-probe-proves-nothing
  (let [r (rig)
        src (assoc (:src r) :alive? (fn [_] (throw (ex-info "no /proc" {}))))]
    (spawn-pid! r "h1" 2000 77)
    (liveness/tick! src)
    (advance! r 100000)
    (is (= ["h1"] (map :agent-id (liveness/tick! src))))))

(deftest pending-pids-keeps-only-pending-agents-with-a-pid
  (is (= {"a" 1}
         (liveness/pending-pids #{"a" "b"} [{:agent "a" :pid 1} {:agent "b"} {:agent "c" :pid 3}])))
  (is (= {} (liveness/pending-pids #{} [{:agent "a" :pid 1}]))))

(deftest reading-the-registry-probes-nothing
  (let [src (liveness/registry-spawn-source
             (constantly (constantly [{:slave/id "l1" :slave/spawned-at 99 :slave/process-pid 7}
                                      {:slave/id "l2" :slave/spawned-at 5}])))]
    (is (= [{:agent "l1" :parent nil :cwd nil :project nil :pid 7 :spawned-at 99}
            {:agent "l2" :parent nil :cwd nil :project nil :spawned-at 5}]
           (liveness/spawns src))
        "the recorded pid is reported, never probed")))

;; -----------------------------------------------------------------------------
;; Reacting to slave changes
;; -----------------------------------------------------------------------------

(deftest the-registry-is-re-read-only-after-a-change
  (let [r (rig)]
    (spawn! r "l1" 2000)
    (liveness/tick! (:src r))
    (let [n @(:reads* r)]
      (dotimes [_ 10] (advance! r 5000) (liveness/tick! (:src r)))
      (is (= n @(:reads* r)) "ten quiet ticks, no registry read")
      (spawn! r "l2" 2000)
      (liveness/tick! (:src r))
      (is (= (inc n) @(:reads* r)) "a change, one read"))))

(deftest a-quiet-feed-is-still-re-read-after-the-refresh-period
  (let [r (rig)]
    (liveness/tick! (:src r))
    (let [n @(:reads* r)]
      (advance! r liveness/refresh-ms)
      (liveness/tick! (:src r))
      (is (= (inc n) @(:reads* r))))))

(deftest without-a-change-feed-every-tick-reads-the-registry
  (let [reads* (atom 0)
        src    (liveness/liveness-source
                {:spawn-source (->StubSpawns (atom []) reads*) :evidence nil :changes nil
                 :channel (reify collect/IShoutSource (attach! [t _] t) (detach! [t] t))
                 :clock (constantly 1000) :window-ms 90000 :tick-ms nil})]
    (collect/attach! src identity)
    (dotimes [_ 3] (liveness/tick! src))
    (is (= 3 @reads*))
    (collect/detach! src)))

(deftest an-unreadable-registry-read-is-not-cached
  (let [r (rig)]
    (spawn! r "l1" 2000)
    (reset! (:spawns* r) nil)
    (is (= [] (liveness/tick! (:src r))))
    (let [n @(:reads* r)]
      (liveness/tick! (:src r))
      (is (= (inc n) @(:reads* r)) "a failed read is retried next tick"))))

(deftest attach-subscribes-to-slave-changes-and-detach-drops-it
  (let [r (rig)]
    (is (contains? @(:subs* r) liveness/changes-key))
    (collect/detach! (:src r))
    (is (empty? @(:subs* r)))))

(deftest a-registry-without-a-change-feed-is-retried-on-the-next-attach
  (let [n   (atom 0)
        r   (rig)
        src (assoc (:src r) :changes (reify probe/ISlaveChanges
                                       (subscribe! [_ _ _] (< 1 (swap! n inc)))
                                       (unsubscribe! [_ _] nil))
                   :subscribed* (atom false) :sink* (atom nil) :since* (atom nil))]
    (collect/attach! src identity)
    (collect/attach! src identity)
    (collect/attach! src identity)
    (is (= 2 @n) "refused once, accepted once, then left alone")
    (collect/detach! src)))

(deftest host-slave-changes-is-soft-off-host
  (let [ch (probe/host-slave-changes)]
    (is (boolean? (probe/subscribe! ch ::probe-test (fn []))))
    (is (nil? (probe/unsubscribe! ch ::probe-test)))))

(deftest a-slave-change-ticks-at-once-on-the-ticker-thread
  (let [ticks (atom 0)
        gate  (java.util.concurrent.CountDownLatch. 1)
        subs* (atom {})
        src   (liveness/liveness-source
               {:spawn-source (reify liveness/ISpawnSource
                                (spawns [_] (swap! ticks inc) (.countDown gate) []))
                :evidence nil :changes (->StubChanges subs*)
                :channel (reify collect/IShoutSource (attach! [t _] t) (detach! [t] t))
                :window-ms 90000 :tick-ms 3600000})]
    (try
      (collect/attach! src identity)
      (is (zero? @ticks) "no tick before the first period or a change")
      ((get @subs* liveness/changes-key))
      (is (.await gate 5 java.util.concurrent.TimeUnit/SECONDS) "the change ran a tick")
      (is (= 1 @ticks))
      (finally (collect/detach! src)))))

(deftest a-burst-of-changes-collapses-into-one-queued-tick
  (let [ticks (atom 0)
        hold  (java.util.concurrent.CountDownLatch. 1)
        subs* (atom {})
        src   (liveness/liveness-source
               {:spawn-source (reify liveness/ISpawnSource
                                (spawns [_]
                                  (.await hold 5 java.util.concurrent.TimeUnit/SECONDS)
                                  (swap! ticks inc)
                                  []))
                :evidence nil :changes (->StubChanges subs*)
                :channel (reify collect/IShoutSource (attach! [t _] t) (detach! [t] t))
                :window-ms 90000 :tick-ms 3600000})]
    (try
      (collect/attach! src identity)
      (let [notify (get @subs* liveness/changes-key)]
        (dotimes [_ 50] (notify)))
      (.countDown hold)
      ;; a marker queued behind the coalesced tick: once it runs, every
      ;; tick the burst could have caused has run
      (let [ran (java.util.concurrent.CountDownLatch. 1)]
        (.execute ^java.util.concurrent.ExecutorService @(:ticker* src) #(.countDown ran))
        (is (.await ran 5 java.util.concurrent.TimeUnit/SECONDS)))
      (is (= 1 @ticks) "fifty changes before the tick ran, one tick")
      (finally (collect/detach! src)))))

(deftest a-change-with-no-ticker-does-nothing
  (let [r (rig)]
    ((get @(:subs* r) liveness/changes-key))
    (is (empty? @(:emitted r)))))
