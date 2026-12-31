(ns hive-agent.swarm.owned-sessions-r3-test
  "Contract tests for review, one deftest per defect
   class; each fails with its fix reverted. Stubs only: a stub /proc root in
   a temp dir, stub ProcessHandle rows, fake ports, temp ledger files. No
   process is started, read from the live table or signalled."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.swarm.owned-sessions :as owned]
            [hive-agent.swarm.owned-sessions-effect :as effect]
            [hive-agent.swarm.reap-effect :as reap-effect]))

(use-fixtures :each
  (fn [f] (owned/reset-all!) (effect/set-ports! effect/inert-ports)
    (try (f) (finally (effect/await-reaps! 5000) (effect/uninstall!) (owned/reset-all!)))))

(def ^:private birth (java.time.Instant/ofEpochMilli 100000))

(defn- tmp-dir [prefix]
  (doto (io/file (System/getProperty "java.io.tmpdir") (str prefix (System/nanoTime))) (.mkdirs)))

(defn- rm-rf [dir] (doseq [f (reverse (file-seq (io/file dir)))] (io/delete-file f true)))

(defn- long-argv
  "A clojure-CLI nREPL argv padded past 16 KB (a long -classpath, as a real
   one is), the marker of ID as its LAST element."
  [id]
  (let [cp (str/join ":" (for [i (range 300)] (str "/home/u/.m2/repository/org/example/lib-" i "/1.0/lib-" i "-1.0.jar")))]
    (cond-> ["/usr/bin/java" "-XX:-OmitStackTraceInFastThrow" "-Dclojure.basis=.cpcache/1.basis"
             "-classpath" cp "clojure.main" "-m" "nrepl.cmdline" "--port" "7931"]
      id (conj (str "-D" owned/tag-property "=" id)))))

(defn- write-cmdline! [proc-root pid argv]
  (let [f (io/file proc-root (str pid) "cmdline")]
    (io/make-parents f)
    (with-open [o (io/output-stream f)]
      (doseq [a argv] (.write o (.getBytes ^String a "UTF-8")) (.write o 0)))
    (.length f)))

(defn- spawn! [owner nm port id]
  (owned/record! (owned/spawn-row owner (owned/mark-spawn-args {:name nm :port port} id) nil 100000 id)))

(defn- ports-with [calls table]
  {:list-sessions (fn [] {:error "no Emacs"})
   :kill-session! (fn [_] {:error "no Emacs"})
   :process-table (fn [] table)
   :signal!       (fn [pid _ sig] (swap! calls conj [pid sig]))
   :sleep!        (fn [_])
   :live-agent?   (constantly false)
   :rss-kb        (constantly nil)
   :now-ms        (constantly 160000)})

(deftest h1-the-host-table-reads-a-16kb-cmdline-and-finds-the-marker-at-its-end
  ;; The JDK's Info.arguments() is EMPTY for this process (cmdline > 4 KB):
  ;; the stub handle says so with :args []. The table must read the argv in
  ;; full from (stub) /proc and so see the marker at its very end.
  (let [root (tmp-dir "owned-proc-")
        argv (long-argv "id-16k")]
    (try
      (is (>= (write-cmdline! root 4242 argv) 16384) "precondition: the stub cmdline is at least 16 KB")
      (let [table (reap-effect/process-table
                   {:handles      (constantly [{:pid 4242 :ppid 1 :exe "/usr/bin/java" :args []
                                                :started-at birth}])
                   :read-cmdline #(reap-effect/proc-cmdline (str root) %)})
            [p]   table]
        (is (= (vec (rest argv)) (:argv p)) "argv read in full, argv[0] dropped as Info does")
        (is (:argv-complete? p))
        (is (= "id-16k" (some->> (:argv p) last (re-find #"=(.*)$") second)))
        (spawn! "ling-a" "s" 7931 "id-16k")
        (is (= 4242 (get-in (effect/identify (owned/row "id-16k") table) [:proc :pid]))
            "the marked JVM is proven, not taken for :gone"))
      (finally (rm-rf root)))))

(deftest h1-a-reap-of-a-long-argv-session-stops-it-instead-of-forgetting-it
  (let [root  (tmp-dir "owned-proc-")
        calls (atom [])]
    (try
      (write-cmdline! root 4242 (long-argv "id-reap"))
      (spawn! "ling-a" "s" 7931 "id-reap")
      (let [table  (reap-effect/process-table
                    {:handles      (constantly [{:pid 4242 :ppid 1 :exe "/usr/bin/java" :args []
                                                 :started-at birth}])
                     :read-cmdline #(reap-effect/proc-cmdline (str root) %)})
            report (effect/reap-agent! "ling-a" (ports-with calls table))]
        (is (= [] (:gone report)) "never :gone while the JVM runs")
        (is (= [4242] (mapv :pid (:stopped report))))
        (is (= [[4242 :term] [4242 :kill]] @calls)))
      (finally (rm-rf root)))))

(deftest h1-an-alive-process-whose-argv-could-not-be-read-keeps-the-row-unproven
  (testing "the table could not read some argv (cmdline unreadable, JDK args empty)"
    (let [calls (atom [])
          table (reap-effect/table-rows [{:pid 4242 :ppid 1 :exe "/usr/bin/java" :args []
                                          :started-at birth}]
                                        (constantly nil))]
      (spawn! "ling-a" "s" 7931 "id-x")
      (is (false? (:argv-complete? (first table))))
      (let [report (effect/reap-agent! "ling-a" (ports-with calls table))]
        (is (= [] (:gone report)))
        (is (= ["id-x"] (mapv :id (:unproven report))))
        (is (= :unproven (:status (owned/row "id-x"))) "kept and reported, not forgotten")
        (is (re-find #"could not be read" (:reason (owned/row "id-x"))))
        (is (= [] @calls) "nothing is signalled"))))
  (testing "the pinned process still runs but no longer shows the marker"
    (owned/reset-all!)
    (let [calls (atom [])
          table [{:pid 4242 :exe "/usr/bin/java" :started-at birth :argv-complete? true
                  :argv ["clojure.main" "-m" "nrepl.cmdline" "--port" "7931"]}]]
      (spawn! "ling-a" "s" 7931 "id-y")
      (owned/pin! "id-y" 4242 (str birth))
      (let [report (effect/reap-agent! "ling-a" (ports-with calls table))]
        (is (= ["id-y"] (mapv :id (:unproven report))))
        (is (some? (owned/row "id-y")))
        (is (= [] @calls)))))
  (testing "evidence of absence: every argv read in full, nothing pinned alive -> :gone"
    (owned/reset-all!)
    (let [table [{:pid 9 :exe "/usr/bin/java" :started-at birth :argv-complete? true :argv ["x"]}]]
      (spawn! "ling-a" "s" 7931 "id-z")
      (is (= ["id-z"] (mapv :id (:gone (effect/reap-agent! "ling-a" (ports-with (atom []) table))))))
      (is (nil? (owned/row "id-z"))))))

(deftest m1-another-hosts-boot-sweep-never-acts-on-this-hosts-rows
  (let [dir   (tmp-dir "owned-ledger-")
        file  (str (io/file dir "shared.edn"))
        here  {:hostname "host-a" :instance "default"}
        there {:hostname "host-b" :instance "default"}
        calls (atom [])
        ports (assoc (ports-with calls [{:pid 4242 :exe "/usr/bin/java" :started-at birth
                                         :argv-complete? true
                                         :argv [(str "-D" owned/tag-property "=a-1")
                                                "-m" "nrepl.cmdline" "--port" "7931"]}])
                     :live-agent? (constantly false))]
    (try
      (testing "the default file is per host and per instance"
        (is (not= (effect/default-file here) (effect/default-file there)))
        (is (not= (effect/default-file here) (effect/default-file (assoc here :instance "second")))))
      (testing "host A persists its ling's row, stamped with its host id"
        (effect/install! {:ports ports :file file :host here :sweep? false})
        (spawn! "ling-a" "s" 7931 "a-1")
        (is (= here (:host (get (owned/<-edn (slurp file)) "a-1"))))
        (effect/uninstall!)
        (owned/reset-all!))
      (testing "host B, even pointed at the same file, restores, sweeps and signals nothing of A's"
        (let [r (effect/install! {:ports ports :file file :host there})]
          (is (= 0 (:rows r)))
          (is (= 0 (:sweeping r))))
        (is (effect/await-reaps! 5000))
        (is (= [] @calls) "no signal to host A's session")
        (is (nil? (owned/row "a-1")))
        (spawn! "ling-b" "t" 7932 "b-1")
        (is (= #{"a-1" "b-1"} (set (keys (owned/<-edn (slurp file)))))
            "B's write keeps A's row, never drops it")
        (effect/uninstall!)
        (owned/reset-all!))
      (testing "host A comes back: its row is restored and swept by A alone"
        (let [r (effect/install! {:ports ports :file file :host here})]
          (is (= 1 (:rows r)))
          (is (= 1 (:sweeping r))))
        (is (effect/await-reaps! 5000))
        (is (= [[4242 :term] [4242 :kill]] @calls))
        (is (= #{"b-1"} (set (keys (owned/<-edn (slurp file)))))))
      (finally (effect/uninstall!) (rm-rf dir)))))

(deftest m1-a-second-jvm-with-the-same-host-id-does-not-take-the-ledger
  ;; The owner lock is per OS process; inside one JVM a second channel's
  ;; tryLock throws OverlappingFileLockException, which counts as "held".
  (let [dir  (tmp-dir "owned-ledger-")
        file (str (io/file dir "l.edn"))
        lock (str file ".owner")]
    (try
      (io/make-parents (io/file lock))
      (with-open [ch (java.nio.channels.FileChannel/open
                      (.toPath (io/file lock))
                      (into-array java.nio.file.OpenOption
                                  [java.nio.file.StandardOpenOption/CREATE
                                   java.nio.file.StandardOpenOption/WRITE]))]
        (let [held (.lock ch)]
          (try
            (spit file (owned/->edn {"x" {:id "x" :owner "ling-x" :status :live :marked? true
                                          :host {:hostname "h" :instance "default"}}}))
            (let [r (effect/install! {:ports (ports-with (atom []) []) :file file
                                      :host {:hostname "h" :instance "default"}})]
              (is (false? (:persisting? r)))
              (is (= 0 (:sweeping r)))
              (is (nil? (owned/row "x")) "the holder's rows are not restored here"))
            (finally (.release held)))))
      (finally (effect/uninstall!) (rm-rf dir)))))

(deftest m2-the-e2e-tests-refuse-to-run-without-the-explicit-opt-in
  (require 'hive-agent.swarm.owned-sessions-e2e-test)
  (let [gate  @(resolve 'hive-agent.swarm.owned-sessions-e2e-test/opt-in?)
        prop  "hive-agent.e2e"
        prior (System/getProperty prop)]
    (try
      (System/clearProperty prop)
      (is (false? (gate)) "a warm-REPL run-tests without the property skips the e2e tests")
      (System/setProperty prop "true")
      (is (true? (gate)))
      (finally (if prior (System/setProperty prop prior) (System/clearProperty prop))))))
