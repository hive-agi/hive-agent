(ns hive-agent.swarm.owned-sessions-test
  "The ledger of long-lived sessions a ling started through hive tools: which
   calls record a session, who owns it, the identity marker, the reap plan
   and the persistence codec. Pure: no Emacs, no JVM."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.swarm.owned-sessions :as owned]))

(use-fixtures :each (fn [f] (owned/reset-all!) (try (f) (finally (owned/reset-all!)))))

(defn- spawn-args [id m]
  (owned/mark-spawn-args (merge {:command "cider spawn"} m) id))

(deftest only-a-code-cider-spawn-is-a-spawn-call
  (is (owned/spawn-call? "code" {:command "cider spawn" :name "s1"}))
  (is (owned/spawn-call? "code" {"command" "cider spawn"}))
  (is (not (owned/spawn-call? "code" {:command "cider eval"})))
  (is (not (owned/spawn-call? "memory" {:command "cider spawn"}))))

(deftest a-session-call-names-the-verb-and-session
  (is (= {:verb "eval-session" :session "s1"}
         (owned/session-call "code" {:command "cider eval-session" :session_name "s1"})))
  (is (= {:verb "kill-session" :session "s1"}
         (owned/session-call "code" {:command "cider kill-session" :name "s1"})))
  (is (nil? (owned/session-call "code" {:command "clojure check"}))))

(deftest a-coordinator-or-human-owns-nothing-here
  (doseq [who ["coordinator" "coordinator:4242" "coordinator-7" "human" "pedro" nil]]
    (is (nil? (owned/spawn-row who {:name "s"} nil 0 "id")) (str who)))
  (is (= "ling-a" (:owner (owned/spawn-row "ling-a" {:name "s"} nil 0 "id")))))

(deftest m2-a-spawn-named-by-session-name-is-recorded
  (let [row (owned/spawn-row "ling-a" {:session_name "s9"} nil 0 "id-9")]
    (is (= "s9" (:session row)))
    (is (= "id-9" (:id row)))))

(deftest the-marker-rides-extra-args-only-where-the-clojure-cli-launches
  (testing "clj and cljel get -J-D<prop>=<id> appended to their own extra args"
    (is (= ["-J-Xmx1g" "-J-Dhive.owned-session=X"]
           (:extra_args (owned/mark-spawn-args {:extra_args ["-J-Xmx1g"]} "X"))))
    (is (= ["-J-Xmx1g" "-J-Dhive.owned-session=X"]
           (:extra_args (owned/mark-spawn-args {"extra_args" "[\"-J-Xmx1g\"]"} "X"))))
    (is (= ["-J-Dhive.owned-session=X"]
           (:extra_args (owned/mark-spawn-args {:repl_type "cljel"} "X")))))
  (testing "cljs, cljw and cljrs cannot carry it: the row says so"
    (is (= {:repl_type "cljs"} (owned/mark-spawn-args {:repl_type "cljs"} "X")))
    (is (false? (:marked? (owned/spawn-row "ling-a" (spawn-args "X" {:name "s" :repl_type "cljs"})
                                           nil 0 "X")))))
  (is (true? (:marked? (owned/spawn-row "ling-a" (spawn-args "X" {:name "s"}) nil 0 "X")))))

(deftest the-spawn-answer-port-wins-even-with-prompt-text-appended
  (let [row (owned/spawn-row "ling-a" {:name "s" :port 7930 :project_dir "/w"}
                             "{\"name\":\"s\",\"port\":7941,\"status\":\"starting\"}\n\n[waiting prompt]" 5 "i")]
    (is (= 7941 (:port row)))
    (is (= "/w" (:project-dir row)))
    (is (= {:kind :cider :status :live :started-ms 5 :spawner "ling-a"}
           (select-keys row [:kind :status :started-ms :spawner])))))

(deftest h1-a-reused-name-is-a-new-row-and-kill-session-forgets-nothing
  (owned/record! (owned/spawn-row "ling-a" (spawn-args "a1" {:name "s"}) nil 0 "a1"))
  (owned/observe-call! "ling-a" "code" {:command "cider kill-session" :session_name "s"} true nil nil nil)
  (is (some? (owned/row "a1")) "kill by name proves nothing; the owner's reap settles it")
  (owned/record! (owned/spawn-row "ling-b" (spawn-args "b1" {:name "s"}) nil 10 "b1"))
  (is (= ["a1" "b1"] (mapv :id (owned/rows-named "s"))))
  (is (= ["a1"] (mapv :id (owned/live-owned-by "ling-a")))))

(deftest recording-and-use
  (owned/record! (owned/spawn-row "ling-a" {:name "s"} nil 0 "i"))
  (owned/note-use! "s" "ling-b")
  (owned/note-use! "unknown" "ling-b")
  (is (= #{"ling-b"} (:users (owned/row "i"))))
  (is (= ["s"] (mapv :session (owned/live-owned-by "ling-a"))))
  (is (empty? (owned/live-owned-by "ling-b"))))

(deftest claiming-takes-only-what-is-live-and-owned
  (owned/record! (owned/spawn-row "ling-a" {:name "s1"} nil 0 "i1"))
  (owned/record! (owned/spawn-row "ling-b" {:name "s2"} nil 0 "i2"))
  (is (= ["i1"] (owned/claim-for-reap! "ling-a")))
  (is (= :reaping (:status (owned/row "i1"))))
  (is (= [] (owned/claim-for-reap! "ling-a")) "a second claim takes nothing")
  (is (= :live (:status (owned/row "i2")))))

(deftest the-reap-plan-hands-a-shared-session-to-a-live-user
  (let [ledger {"m" {:id "m" :session "mine" :owner "a" :users #{} :status :reaping}
                "s" {:id "s" :session "shared" :owner "a" :users #{"b" "c"} :status :live}
                "d" {:id "d" :session "dead-u" :owner "a" :users #{"c"} :status :live}
                "f" {:id "f" :session "failed" :owner "a" :users #{} :status :unproven}
                "t" {:id "t" :session "theirs" :owner "b" :users #{} :status :live}}
        {:keys [stop hand-off]} (owned/reap-plan ledger "a" #{"b"})]
    (is (= #{"mine" "dead-u"} (set (map :session stop))))
    (is (= [["shared" "b"]] (mapv (fn [[r o]] [(:session r) o]) hand-off)))))

(deftest m3-the-ledger-round-trips-through-edn
  (owned/record! (assoc (owned/spawn-row "ling-a" (spawn-args "i" {:name "s" :port 7931}) nil 5 "i")
                        :pid 42 :proc-start "2026-11-11T10:00:00Z" :status :reaping))
  (let [back (owned/<-edn (owned/->edn (owned/ledger)))]
    (is (= (assoc (owned/row "i") :status :live) (get back "i"))
        "a row a dead host was reaping is :live again, for the boot sweep"))
  (is (nil? (owned/<-edn "not edn {")))
  (is (= {} (owned/<-edn "{\"x\" {:id \"y\"}}")) "a row whose key is not its id is dropped"))

(deftest every-change-reaches-the-hook
  (let [seen (atom 0)]
    (owned/set-on-change! (fn [_] (swap! seen inc)))
    (owned/record! (owned/spawn-row "ling-a" {:name "s"} nil 0 "i"))
    (owned/mark! "i" :unproven "x")
    (owned/forget! "i")
    (is (= 3 @seen))))
