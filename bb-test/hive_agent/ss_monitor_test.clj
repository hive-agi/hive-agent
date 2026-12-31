(ns hive-agent.ss-monitor-test
  "The no-JVM snapshot watcher over fixture snapshots. Runs under babashka:
   `bb test:bb`. Fixtures in bb-test/fixtures/ss-monitor:
     snapshot-a      head 4, mixed key orders (map-namespace, project-first,
                     plain namespaced keys)
     snapshot-b      the same log grown to head 7, top-level keys reordered,
                     an unknown tagged literal in one detail
     snapshot-reset  a new epoch (the host restarted), head 1
     snapshot-torn   snapshot-b cut mid-write"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.ss-monitor :as ssm]))

(def ^:private dir "bb-test/fixtures/ss-monitor/")

(defn- fixture [n] (slurp (io/file (str dir n ".edn"))))
(defn- snap [n] (ssm/read-snapshot (fixture n)))
(defn- receptor [& argv] (:receptor (ssm/parse-args argv)))

(defn- run
  "Fold `snaps` (fixture names or nil = unreadable) through `step` from a
   fresh state. -> {:state s :lines [[line ...] per poll]}."
  [receptor from-start? names]
  (reduce (fn [{:keys [state lines]} n]
            (let [{s :state l :lines} (ssm/step (when n (snap n)) state receptor)]
              {:state s :lines (conj lines l)}))
          {:state (ssm/initial-state from-start?) :lines []}
          names))

(deftest snapshot-is-read-as-edn-whatever-the-key-order
  (let [a (snap "snapshot-a") b (snap "snapshot-b")]
    (is (= {:epoch "ep-1" :head 4} (select-keys a [:epoch :head])))
    (is (= [1 2 3 4] (mapv first (:entries a))))
    (is (= {:epoch "ep-1" :head 7} (select-keys b [:epoch :head])) "top-level key order is irrelevant")
    (is (= "hive-carto" (:sense/project (second (nth (:entries a) 1)))) "a project-first entry still parses")
    (is (= :sense/blocked (:sense/class (second (nth (:entries a) 2)))))
    (is (= "s6" (:sense/id (second (nth (:entries b) 5)))) "an unknown tag does not fail the read"))
  (testing "unreadable snapshots are nil, never a partial log"
    (doseq [t [(fixture "snapshot-torn") "" "   " "junk" "{:log {:entries \"x\"}}" "[1 2]" "{:cursors {}}"]]
      (is (nil? (ssm/read-snapshot t)) (pr-str (subs t 0 (min 30 (count t))))))))

(deftest first-readable-snapshot-seeds-and-only-new-senses-print
  (let [{:keys [state lines]} (run (receptor "--parent" "*") false ["snapshot-a" "snapshot-a" "snapshot-b"])]
    (is (= [[] []] (subvec lines 0 2)) "the first snapshot only seeds the cursor")
    (is (= ["1970-01-01T00:00:05Z rate-limited cc-a [hive-agent] HTTP 429 from provider"
            "1970-01-01T00:00:06Z error other-ling [hive-compose] boom, ping 6fe2d4c2"
            "1970-01-01T00:00:07Z blocked cc-b-w-1-x [hive-carto] great-grandchild"]
           (nth lines 2)))
    (is (= 7 (:cursor state)))))

(deftest never-replays-when-the-snapshot-is-unreadable-at-start
  (testing "absent, then torn, then readable: the readable one only seeds"
    (let [{:keys [state lines]} (run (receptor) false [nil "snapshot-torn" nil])]
      (is (nil? (:cursor state)) "still unseeded")
      (is (every? empty? lines)))
    (let [r (receptor "--parent" "*")
          {st :state} (run r false [nil nil])
          snap-torn   (ssm/read-snapshot (fixture "snapshot-torn"))
          {st1 :state l1 :lines} (ssm/step snap-torn st r)
          {st2 :state l2 :lines} (ssm/step (snap "snapshot-b") st1 r)]
      (is (= st st1))
      (is (= [] l1 l2) "the 7 retained senses are NOT replayed")
      (is (= 7 (:cursor st2)))))
  (testing "a torn read mid-watch changes nothing and loses nothing"
    (let [{:keys [lines]} (run (receptor "--parent" "*") false ["snapshot-a" "snapshot-torn" nil "snapshot-b"])]
      (is (= [[] [] []] (subvec lines 0 3)))
      (is (= 3 (count (nth lines 3)))))))

(deftest from-start-prints-the-retained-log
  (let [{:keys [lines]} (run (receptor "--parent" "*") true ["snapshot-a"])]
    (is (= 3 (count (first lines))) "the opt-in commit sense is not heard without --classes commit")
    (is (= "1970-01-01T00:00:02Z ask cc-b [hive-carto] May I push?" (second (first lines))) "newlines collapse")))

(deftest a-new-epoch-is-read-from-its-start
  (let [{:keys [lines state]} (run (receptor "--parent" "*") false ["snapshot-b" "snapshot-reset"])]
    (is (= ["1970-01-01T00:00:09Z blocked cc-a [hive-agent] after restart"] (second lines)))
    (is (= {:epoch "ep-2" :cursor 1} (select-keys state [:epoch :cursor])))))

(deftest filters-parent-agents-classes-text
  (let [lines (fn [& argv] (first (:lines (run (apply receptor argv) true ["snapshot-b"]))))
        agents-of (fn [ls] (mapv #(nth (str/split % #" ") 2) ls))]
    (testing "parent: exactly that parent"
      (is (= ["cc-a" "cc-b" "cc-a"] (agents-of (lines "--parent" "coordinator:6fe2d4c2"))))
      (is (= ["other-ling"] (agents-of (lines "--parent" "coordinator:45a1f993"))))
      (is (= 6 (count (lines "--parent" "all"))) "all/* lift the parent filter"))
    (testing "agents: the agent and its whole lineage"
      (is (= ["cc-b" "cc-b-w-1" "cc-b-w-1-x"] (agents-of (lines "--agents" "cc-b"))))
      (is (= ["cc-b-w-1" "cc-b-w-1-x"] (agents-of (lines "--agents" "cc-b-w-1")))))
    (testing "classes: named classes only; commit only when named"
      (is (= ["cc-b-w-1" "cc-b-w-1-x"] (agents-of (lines "--classes" "blocked"))))
      (is (= ["cc-b" "cc-a"] (agents-of (lines "--classes" "ask,sense/rate-limited"))))
      (is (= ["cc-a"] (agents-of (lines "--classes" "commit")))))
    (testing "projects"
      (is (= ["cc-b" "cc-b-w-1" "cc-b-w-1-x"] (agents-of (lines "--projects" "hive-carto")))))
    (testing "text: case-insensitive substring"
      (is (= ["other-ling"] (agents-of (lines "--text" "6FE2D4C2"))))
      (is (= [] (lines "--text" "nowhere"))))
    (testing "filters compose"
      (is (= ["cc-b-w-1-x"] (agents-of (lines "--agents" "cc-b" "--classes" "blocked" "--text" "great")))))))

(deftest parse-args-flags-and-errors
  (is (= {:from-start? false :interval-ms 1000 :max-misses 60
          :receptor {:agents #{} :projects #{} :classes #{}}}
         (ssm/parse-args [])))
  (is (= {:from-start? true :interval-ms 250 :max-misses 3 :path "/tmp/s.edn"
          :receptor {:parent "root" :agents #{"a" "b"} :projects #{"p"}
                     :classes #{:sense/ask :sense/blocked} :text "push"}}
         (ssm/parse-args ["--path" "/tmp/s.edn" "--parent" "root" "--agents" "a,b" "--projects" "p"
                          "--classes" "blocked, ask" "--text" "push" "--from-start"
                          "--interval-ms" "250" "--max-misses" "3"])))
  (is (= {:error "unknown flag --bogus"} (ssm/parse-args ["--bogus" "x"])))
  (is (= {:error "--parent needs a value"} (ssm/parse-args ["--parent"])))
  (is (= {:error "--interval-ms needs a positive integer"} (ssm/parse-args ["--interval-ms" "0"])))
  (is (= {:error "--max-misses needs a positive integer"} (ssm/parse-args ["--max-misses" "x"]))))

(deftest tail-loop-reads-a-real-file-read-only-and-gives-up-when-unreadable
  (let [f (java.io.File/createTempFile "ss-monitor" ".edn")]
    (try
      (spit f (fixture "snapshot-a"))
      (let [load!   (ssm/file-loader (.getPath f))
            emitted (atom [])
            polls   (atom 0)
            mtime   (.lastModified f)
            final   (ssm/tail! {:load! load! :emit! #(swap! emitted conj %)
                                :sleep! (fn [_] (when (= 1 @polls)
                                                  (spit f (fixture "snapshot-b"))
                                                  (.setLastModified f (+ mtime 2000))))
                                :continue? #(< (swap! polls inc) 3)}
                               (receptor "--parent" "*") false 1)]
        (is (= 3 (count @emitted)) "only the senses appended after the seed")
        (is (= 7 (:cursor final)))
        (is (= (fixture "snapshot-b") (slurp f)) "never writes the snapshot"))
      (finally (io/delete-file f true))))
  (let [polls (atom 0)
        final (ssm/tail! {:load! (ssm/file-loader "/nonexistent/ss.edn") :emit! (fn [_])
                          :sleep! (fn [_]) :continue? #(do (swap! polls inc) true) :max-misses 3}
                         (receptor) false 1)]
    (is (= :snapshot-unreadable (:failed final)))
    (is (nil? (:cursor final)))
    (is (= 2 @polls) "gives up on the 3rd consecutive miss")))
