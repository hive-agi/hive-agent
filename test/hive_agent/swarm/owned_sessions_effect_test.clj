(ns hive-agent.swarm.owned-sessions-effect-test
  "Reaping what a ling owns, on a fake Emacs and a fake process table. No
   Emacs is asked and no process is spawned or signalled. One deftest per
   defect class of review (H1, H2, M1, M3, M4); each
   fails with its fix reverted."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.swarm.owned-sessions :as owned]
            [hive-agent.swarm.owned-sessions-effect :as effect]))

(use-fixtures :each
  (fn [f] (owned/reset-all!) (effect/set-ports! effect/inert-ports)
    (try (f) (finally (effect/await-reaps! 5000)
                      (owned/reset-all!) (effect/set-ports! effect/inert-ports)))))

(def ^:private birth (java.time.Instant/ofEpochMilli 100000))

(defn- jvm
  "A process row: pid, --port, and the marker of ID (nil = none)."
  [pid port id & {:keys [started] :or {started birth}}]
  {:pid pid :exe "/usr/bin/java" :started-at started
   :argv (cond-> ["-XX:-OmitStackTraceInFastThrow"]
           id (conj (str "-Dhive.owned-session=" id))
           true (into ["clojure.main" "-m" "nrepl.cmdline" "--port" (str port)]))})

(defn- fake-ports
  "Ports recording every effect into CALLS. TABLE is the process table (a
   fn or a vector); ENTRIES Emacs' `cider sessions`; KILL-OK? its kill-session."
  [calls {:keys [table entries kill-ok? live]}]
  {:list-sessions (fn [] (swap! calls conj [:list]) (if entries {:ok entries} {:error "down"}))
   :kill-session! (fn [nm] (swap! calls conj [:kill-session nm])
                    (if kill-ok? {:ok true} {:error "Emacs did not answer"}))
   :process-table (fn [] (if (fn? table) (table) table))
   :signal!       (fn [pid _ sig] (swap! calls conj [:signal pid sig]))
   :sleep!        (fn [_])
   :live-agent?   (fn [id] (contains? (or live #{}) id))
   :rss-kb        (fn [pid] (when (= pid 4242) 812345))
   :now-ms        (constantly 160000)})

(defn- spawn!
  "Record a marked spawn of NM by OWNER under ID, as the bridge does."
  [owner nm port id & [extra]]
  (owned/record! (owned/spawn-row owner (owned/mark-spawn-args (merge {:name nm :port port} extra) id)
                                  nil 100000 id)))

(defn- effects [calls] (filterv #(#{:kill-session :signal} (first %)) @calls))

(deftest a-proven-session-is-stopped-through-emacs
  (let [calls (atom [])
        alive (atom true)
        ports (fake-ports calls {:table #(if @alive [(jvm 4242 7931 "i1")] [])
                                 :entries [{:name "s1" :agent-id "ling-a" :port 7931}]
                                 :kill-ok? true})
        ports (assoc ports :kill-session! (fn [nm] (swap! calls conj [:kill-session nm])
                                            (reset! alive false) {:ok true}))]
    (spawn! "ling-a" "s1" 7931 "i1")
    (let [report (effect/reap-agent! "ling-a" ports)]
      (is (= [[:kill-session "s1"]] (effects calls)))
      (is (= [:session-port] (mapv :via (:stopped report))))
      (is (nil? (owned/row "i1"))))))

(deftest h1-a-reused-name-owned-by-someone-else-is-never-killed
  (testing "the ling's session is gone; a coordinator's session now has its name and port"
    (let [calls (atom [])
          ports (fake-ports calls {:table [(jvm 5000 7931 nil)]
                                   :entries [{:name "s1" :agent-id "coordinator" :port 7931}]
                                   :kill-ok? true})]
      (spawn! "ling-a" "s1" 7931 "i1")
      (let [report (effect/reap-agent! "ling-a" ports)]
        (is (= [] (effects calls)) "no kill-session by name, no signal")
        (is (= ["i1"] (mapv :id (:gone report))))
        (is (nil? (owned/row "i1"))))))
  (testing "the ling's JVM still runs, but Emacs' entry of that name belongs to another ling"
    (let [calls (atom [])
          ports (fake-ports calls {:table [(jvm 4242 7932 "i2")]
                                   :entries [{:name "s2" :agent-id "ling-b" :port 7932}]
                                   :kill-ok? true})]
      (spawn! "ling-a" "s2" 7932 "i2")
      (effect/reap-agent! "ling-a" ports)
      (is (= [[:signal 4242 :term] [:signal 4242 :kill]] (effects calls))
          "only the marked process is signalled; Emacs is never told to kill by name"))))

(deftest h2-a-recycled-port-or-pid-is-never-signalled
  (testing "another nREPL born after the spawn now holds the session's port"
    (let [calls (atom [])
          ports (fake-ports calls {:table [(jvm 6000 7931 nil :started (java.time.Instant/ofEpochMilli 200000))]
                                   :kill-ok? false})]
      (spawn! "ling-a" "s1" 7931 "i1")
      (is (= ["i1"] (mapv :id (:gone (effect/reap-agent! "ling-a" ports)))))
      (is (= [] (effects calls)))))
  (testing "the pinned pid was reused by a process without the marker"
    (let [calls (atom [])
          ports (fake-ports calls {:table [(jvm 4242 7931 nil :started (java.time.Instant/ofEpochMilli 300000))]})]
      (spawn! "ling-a" "s2" 7931 "i2")
      (owned/pin! "i2" 4242 (str birth))
      (effect/reap-agent! "ling-a" ports)
      (is (= [] (effects calls)))))
  (testing "a port-in-use retry: the marked JVM runs on another port than recorded"
    (let [calls (atom [])
          ports (fake-ports calls {:table [(jvm 6100 7931 nil) (jvm 6200 7944 "i3")]
                                   :entries [{:name "s3" :agent-id "ling-a" :port 7944}]
                                   :kill-ok? false})]
      (spawn! "ling-a" "s3" 7931 "i3")
      (effect/reap-agent! "ling-a" ports)
      (is (= [[:kill-session "s3"] [:signal 6200 :term] [:signal 6200 :kill]] (effects calls))
          "the JVM on the recorded port 7931 is never touched"))))

(deftest a-reap-that-cannot-prove-ownership-does-nothing-and-says-so
  (doseq [[label row-extra table]
          [["no marker (cljs)" {:repl_type "cljs"} [(jvm 4242 7931 nil)]]
           ["process table unreadable" {} nil]
           ["two processes carry the marker" {} [(jvm 1 7931 "i") (jvm 2 7931 "i")]]]]
    (testing label
      (owned/reset-all!)
      (let [calls (atom [])]
        (spawn! "ling-a" "s" 7931 "i" row-extra)
        (let [report (effect/reap-agent! "ling-a" (fake-ports calls {:table table :kill-ok? true
                                                                      :entries [{:name "s" :agent-id "ling-a" :port 7931}]}))]
          (is (= [] (effects calls)))
          (is (= ["i"] (mapv :id (:unproven report))))
          (is (= :unproven (:status (owned/row "i"))))
          (is (string? (:reason (owned/row "i")))))))))

(deftest a-session-a-live-agent-uses-is-handed-off-not-killed
  (let [calls (atom [])]
    (spawn! "ling-a" "s1" 7931 "i1")
    (owned/note-use! "s1" "ling-b")
    (let [report (effect/reap-agent! "ling-a" (fake-ports calls {:table [(jvm 4242 7931 "i1")]
                                                                 :live #{"ling-b"}}))]
      (is (= [] (effects calls)))
      (is (= [{:id "i1" :session "s1" :owner "ling-b"}] (:handed-off report)))
      (is (= "ling-b" (:owner (owned/row "i1")))))))

(deftest a-ling-with-nothing-owned-reaps-nothing
  (let [calls (atom [])]
    (spawn! "ling-b" "s2" 7933 "i2")
    (is (= {:stopped [] :gone [] :unproven [] :failed [] :handed-off []}
           (effect/reap-agent! "ling-a" (fake-ports calls {:table [] :kill-ok? true}))))
    (is (= [] @calls))
    (is (some? (owned/row "i2")))))

(deftest the-status-lists-owner-age-and-rss
  (let [calls (atom [])]
    (spawn! "ling-a" "s1" 7931 "i1")
    (let [[row :as rows] (effect/status-rows (fake-ports calls {:table [(jvm 4242 7931 "i1")]}))]
      (is (= 1 (count rows)))
      (is (= {:session "s1" :owner "ling-a" :port 7931 :status :live
              :age-ms 60000 :pid 4242 :rss-kb 812345}
             (select-keys row [:session :owner :port :status :age-ms :pid :rss-kb])))
      (is (= [] (effects calls)) "status is read-only"))))
