(ns hive-agent.sixth-sense.pack-test
  "`ss pack` over the real sources of the process: a sensorium that is told
   shouts, the turn leases, the finished runs, and a stub of the host registry.
   Every test reads the answer a lead gets."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing use-fixtures]]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.state :as state]
            [hive-agent.swarm.wip-queue :as wip-queue]
            [hive-agent.tools.caller :as caller]
            [hive-mcp.swarm.datascript.queries :as registry]
            [hive-agent.swarm.hivemind.ask :as ask]
            [hive-agent.sixth-sense.pack.sources :as sources]))

(def ^:private minute 60000)

(def ^:private clock (atom 0))

(def ^:dynamic *ears* nil)

(def ^:private rows (atom []))

(defn- settled!
  "Wait until no reading of a source is in flight, as a slow one of the test
   before can be."
  []
  (loop [n 0]
    (when (and (seq @@#'sources/in-flight) (< n 500))
      (Thread/sleep 10)
      (recur (inc n)))))

(defn- fresh-host [t]
  (settled!)
  (finished/reset-all!)
  (reset! rows [])
  (reset! clock (System/currentTimeMillis))
  (let [ears (state/->sensorium {:clock #(deref clock)})]
    (try
      (binding [*ears* ears]
        (with-redefs [state/default-sensorium (constantly ears)
                      registry/get-all-slaves (fn [& _] @rows)]
          (t)))
      (finally
        (run! ledger/deregister! (keys (ledger/entries)))
        (finished/reset-all!)))))

(use-fixtures :each fresh-host)

(defn- shout!
  "`agent`, a child of :parent (default lead), shouts `minutes` ago."
  [minutes agent event-type message & {:keys [parent] :or {parent "lead"} :as data}]
  (reset! clock (- (System/currentTimeMillis) (long (* minutes minute))))
  (state/sense! *ears* {:agent-id agent :event-type event-type :message message
                        :data (merge {:parent-id parent :project-id "p"} (dissoc data :parent))})
  (reset! clock (System/currentTimeMillis)))

(defn- lease!
  ([agent parent] (lease! agent parent {}))
  ([agent parent extra]
   (ledger/register! agent {:parent-id parent
                            :budget*   (atom (merge (budget/mark-used (budget/initial {:max-turns 40}) 5) extra))})))

(defn- row! [id parent & {:as more}]
  (swap! rows conj (merge {:slave/id id :slave/parent parent} more)))

(defn- pack
  ([] (pack "lead"))
  ([caller]
   (let [r (tool/handle-ss {} (cond-> {:command "ss pack"} caller (assoc :_caller_id caller)))]
     (assoc (json/read-str (:text r) :key-fn keyword)
            ::error? (boolean (:isError r))
            ::size (count (:text r))))))

(defn- outcomes [answer] (into {} (map (juxt :agent :outcome)) (:children answer)))

(defn- line
  "The line of the text about `agent`."
  [answer agent]
  (some #(when (str/starts-with? % (str "- " agent ": ")) %) (str/split-lines (:text answer))))

(def ^:private long-text (str/join " " (repeat 290 "long words")))

;; =============================================================================
;; A source that does not answer (B1, N6)
;; =============================================================================

(deftest a-registry-that-cannot-be-read-is-not-an-empty-pack
  (with-redefs [registry/get-all-slaves (fn [& _] (throw (ex-info "registry down" {})))]
    (testing "nothing else knows a child"
      (let [answer (pack)]
        (is (not (str/includes? (:text answer) "no children recorded")))
        (is (str/includes? (:text answer) "INCOMPLETE: the swarm registry cannot be read"))
        (is (= ["the swarm registry cannot be read"] (:incomplete answer)))))
    (testing "a ling that only shouted progress is known by its beat"
      (shout! 1 "k" :progress "turn 3")
      (let [answer (pack)]
        (is (= {"k" "running"} (outcomes answer)))
        (is (str/includes? (:text answer) "INCOMPLETE"))))))

(deftest a-slow-registry-does-not-hold-the-answer
  (shout! 1 "k" :completed "merged #12")
  (with-redefs [registry/get-all-slaves (fn [& _] (Thread/sleep 3000) [])]
    (let [start  (System/nanoTime)
          answer (pack)
          ms     (/ (- (System/nanoTime) start) 1e6)]
      (is (< ms 2000))
      (is (= {"k" "completed"} (outcomes answer)))
      (is (str/includes? (:text answer) "INCOMPLETE: the swarm registry did not answer in time")))))

(deftest a-source-that-hangs-costs-one-thread
  (let [gate    (promise)
        asked   (atom 0)
        source  {:name "the stuck source"
                 ;; it does not hear an interrupt, like one that waits for a lock
                 :read (fn [] (swap! asked inc)
                         (loop [] (or (try (deref gate 5 nil) (catch InterruptedException _ nil)) (recur))))}
        sources {:stuck source :good {:name "the good source" :read (constantly [1])}}
        late    {:values {:good [1]} :failed ["the stuck source did not answer in time"]}]
    (try
      (is (= late (sources/read-all sources 600)))
      (let [start (System/nanoTime)]
        (is (= [late late late] (vec (repeatedly 3 #(sources/read-all sources 600)))))
        (is (< (/ (- (System/nanoTime) start) 1e6) 1500) "late for one call is late for the next at once"))
      (is (= 1 @asked))
      (finally (deliver gate [2])))
    (testing "once it has ended it is read again"
      (settled!)
      (is (= {:values {:stuck [2] :good [1]} :failed []} (sources/read-all sources 5000)))
      (is (= 2 @asked)))))

(deftest a-host-that-answers-is-complete
  (let [answer (pack)]
    (is (not (contains? answer :incomplete)))
    (is (str/starts-with? (:text answer) "Pack of lead: no children recorded."))))

;; =============================================================================
;; Which end counts (B2)
;; =============================================================================

(deftest an-error-that-a-completion-followed-is-not-the-end
  (testing "an error shout, then the same run completed"
    (shout! 3 "a" :error "gate red, fixing it")
    (shout! 2 "a" :progress "fixed")
    (shout! 1 "a" :completed "merged #12")
    (finished/record! "a" {:run-id "r1" :termination :completed :parent-id "lead"}))
  (testing "a warning is an alias of an error"
    (shout! 3 "b" :warn "disk is 80% full")
    (shout! 1 "b" :completed "merged #13"))
  (testing "the same name run again"
    (shout! 20 "c" :error "provider 500" :run-id "r1")
    (shout! 10 "c" :completed "merged #14" :run-id "r2"))
  (testing "a long error text does not hide the completion"
    (shout! 3 "d" :error long-text)
    (shout! 1 "d" :completed "merged #15"))
  (let [answer (pack)]
    (is (= {"a" "completed" "b" "completed" "c" "completed" "d" "completed"} (outcomes answer)))
    (is (= [] (:blocked answer)))
    (is (str/includes? (line answer "a") "merged #12"))
    (is (str/includes? (line answer "c") "earlier: failed"))))

(deftest the-newest-run-of-a-name-decides
  (shout! 20 "c" :completed "merged #14" :run-id "r1")
  (shout! 10 "c" :error long-text :run-id "r2")
  (let [answer (pack)]
    (is (= {"c" "failed"} (outcomes answer)))
    (is (str/includes? (line answer "c") "earlier: completed") "kept although the reason is cut")))

(deftest a-suspect-completion-stays-suspect-beside-its-finished-run
  (shout! 1 "mute" :completed "Agent mute completed: done" :run-id "r1" :suspect :no-deliverable)
  (shout! 3 "stuck" :blocked "no access to the repo, cannot push")
  (shout! 1 "stuck" :completed "bb-ling exit — completed variant=completed turns=9 tool-calls=1" :run-id "r1")
  (doseq [id ["mute" "stuck"]]
    (finished/record! id {:run-id "r1" :termination :completed :parent-id "lead"}))
  (testing "the suspicion about an older run is not about this one"
    (shout! 60 "again" :completed "done" :run-id "r1" :suspect :no-deliverable)
    (shout! 1 "again" :completed "merged" :run-id "r2")
    (finished/record! "again" {:run-id "r2" :termination :completed :parent-id "lead"}))
  (let [answer (pack)]
    (is (= {"mute" "no-deliverable" "stuck" "ended-blocked" "again" nil}
           (into {} (map (juxt :agent :suspect)) (:children answer))))
    (is (str/includes? (line answer "mute") "suspect no-deliverable"))
    (is (str/includes? (line answer "stuck") "suspect ended-blocked"))))

(deftest a-later-run-that-went-silent-is-unknown
  (shout! 90 "gone" :completed "merged #1" :run-id "r1" :suspect :no-deliverable)
  (shout! 60 "gone" :started "go" :run-id "r2")
  (shout! 45 "gone" :progress "bb-ling turn 7" :run-id "r2")
  (shout! 90 "back" :completed "merged #1" :run-id "r1")
  (shout! 25 "back" :progress "bb-ling turn 7" :run-id "r2")
  (testing "late words that name no run may be of a new one"
    (shout! 9 "words" :completed "merged #1" :run-id "r1")
    (shout! 2 "words" :progress "one more line"))
  (testing "late words of the run that ended are not"
    (shout! 9 "same" :completed "merged #1" :run-id "r1")
    (shout! 2 "same" :progress "bb-ling turn 8" :run-id "r1"))
  (let [answer (pack)]
    (is (= {"gone" "unknown" "back" "running" "words" "unknown" "same" "completed"} (outcomes answer)))
    (is (= ["same"] (:landed answer)))
    (is (not-any? :suspect (:children answer)))
    (is (str/includes? (line answer "gone") "a later run has no end on record; last heard 45 min ago; earlier: completed"))
    (is (str/includes? (line answer "words") "no start of a new run is on record"))))

(deftest a-start-opens-a-new-run-that-names-no-id
  (doseq [id ["works" "silent"]] (shout! 90 id :completed "merged #1"))
  (shout! 40 "silent" :started "go")
  (shout! 9 "works" :started "go")
  (shout! 2 "works" :progress "turn 4")
  (let [answer (pack)]
    (is (= {"works" "running" "silent" "unknown"} (outcomes answer)))
    (is (str/includes? (line answer "silent") "a later run has no end on record"))))

(deftest an-old-finished-run-never-beats-something-newer
  (doseq [id ["failed" "works" "silent"]]
    (finished/record! id {:run-id "chat-1" :termination :completed :parent-id "lead"
                          :ended-at (- (System/currentTimeMillis) (* 60 minute))}))
  (shout! 5 "failed" :error "provider 500" :run-id "loop-2")
  (shout! 5 "works" :started "go")
  (shout! 1 "works" :progress "turn 4")
  (shout! 40 "silent" :progress "turn 4" :run-id "loop-2")
  (testing "a record says when it was made"
    (shout! 5 "ended" :error "gate red")
    (finished/record! "ended" {:run-id "chat-1" :termination :completed :parent-id "lead"}))
  (is (= {"failed" "failed" "works" "running" "silent" "unknown" "ended" "completed"} (outcomes (pack)))))

;; =============================================================================
;; Chains of resumed runs (B3)
;; =============================================================================

(deftest a-chain-of-resumed-runs-is-one-child
  (doseq [[i id turns] [[0 "once" 42] [1 "once-wg1" 48] [2 "once-wg2" 53] [3 "once-wg3" 56] [4 "once-wg4" 62]]]
    (shout! (- 60 i) id :parked (str "bb-ling exit — parked variant=parked turns=" turns " tool-calls=1")
            :run-id (str "r" i) :termination :parked :awaiter-id (str "aw" i)))
  (shout! 1 "once-wg5" :completed "bb-ling exit — completed variant=completed turns=67 tool-calls=1" :run-id "r5")
  (let [answer (pack)]
    (is (= {"once-wg5" "completed"} (outcomes answer)))
    (is (= 67 (get-in answer [:turns :used])))
    (is (= [["once-wg5"] [] []] ((juxt :landed :blocked :open) answer)))
    (is (str/includes? (line answer "once-wg5") "resumed after 5 parked runs"))))

(deftest a-failed-run-and-the-run-that-continued-it-both-show
  (shout! 9 "kid" :error "provider 500")
  (shout! 1 "kid-r1" :completed "merged #12")
  (let [answer (pack)]
    (is (= {"kid-r1" "completed"} (outcomes answer)))
    (is (str/includes? (line answer "kid-r1") "continues kid (failed)"))))

(deftest the-newest-run-of-a-chain-is-the-latest-and-not-the-longest-name
  (shout! 20 "kid-r1" :completed "merged")
  (shout! 5 "kid" :error "provider 500")
  (testing "a later run nobody heard of is not hidden behind the completed one"
    (shout! 20 "mute" :completed "merged")
    (row! "mute-r1" "lead"))
  (testing "a first run of which nothing is left is"
    (row! "old" "lead")
    (shout! 5 "old-r1" :completed "merged"))
  (testing "a spawn that waits comes after every end"
    (shout! 5 "next-r1" :completed "merged"))
  (with-redefs [wip-queue/asked-children (constantly [{:id "next" :parent "lead"}])
                wip-queue/waiting-rows   (constantly [])]
    (let [answer (pack)]
      (is (= {"kid" "failed" "mute-r1" "unknown" "old-r1" "completed" "next" "never-started"} (outcomes answer)))
      (is (= ["old-r1"] (:landed answer)))
      (is (str/includes? (line answer "kid") "continues kid-r1 (completed)")))))

;; =============================================================================
;; Waves (B4)
;; =============================================================================

(deftest the-root-of-a-wave-is-no-child
  (row! "wave-847b271c" "lead")
  (doseq [m ["wave-847b271c-m0" "wave-847b271c-m1"]]
    (row! m "lead")
    (shout! 1 m :completed "merged"))
  (let [expected {"wave-847b271c-m0" "completed" "wave-847b271c-m1" "completed"}]
    (is (= expected (outcomes (pack))))
    (testing "not even when the liveness watch says that it never started"
      (shout! 0 "wave-847b271c" :never-started "no sign of life")
      (is (= expected (outcomes (pack)))))))

;; =============================================================================
;; Silence and asks (B5, N8)
;; =============================================================================

(deftest a-silent-child-is-not-working
  (shout! 29 "quiet" :progress "turn 5")
  (shout! 300 "leased" :progress "turn 5")
  (lease! "leased" "lead")
  (shout! 2 "busy" :progress "turn 5")
  (let [answer (pack)]
    (is (= #{"running"} (set (vals (outcomes answer)))))
    (is (str/includes? (line answer "quiet") "silent for 29 min"))
    (is (str/includes? (line answer "leased") "silent for 300 min"))
    (is (not (str/includes? (line answer "quiet") "working")))
    (is (str/includes? (line answer "busy") "working, idle 2 min"))
    (is (= {"quiet" 29 "leased" 300 "busy" 2}
           (into {} (map (juxt :agent :idle-min)) (:children answer))))))

(deftest an-ask-shows-until-it-is-answered-or-over
  (let [ask! #(shout! 31 % :ask "may I drop the table?" :ask-id (str "ask-" %))]
    (run! ask! ["open" "answered" "over"])
    (run! #(lease! % "lead") ["open" "answered"])
    (state/answered! *ears* "ask-answered")
    (shout! 1 "over" :completed "merged"))
  (let [answer (pack)]
    (is (str/includes? (line answer "open") "reply to ask-open"))
    (is (str/includes? (line answer "open") "may I drop the table?"))
    (is (not (str/includes? (line answer "answered") "ask-answered")))
    (is (not (str/includes? (line answer "over") "ask-over")))))

(deftest an-ask-of-a-run-that-ended-is-over-when-the-next-one-runs
  (shout! 30 "kid" :ask "may I drop the table?" :ask-id "ask-old" :run-id "r1")
  (shout! 20 "kid" :error "provider 500" :run-id "r1")
  (shout! 5 "kid" :ask "may I push?" :ask-id "ask-new" :run-id "r2")
  (lease! "kid" "lead")
  (let [answer (pack)]
    (is (= {"kid" "running"} (outcomes answer)))
    (is (str/includes? (line answer "kid") "asks (reply to ask-new)"))
    (is (not (str/includes? (line answer "kid") "drop the table")))))

(deftest late-chatter-does-not-wake-a-parked-run
  (shout! 5 "kid" :parked "waits" :run-id "r1" :termination :parked :awaiter-id "aw-1")
  (shout! 3 "kid" :progress "one more line")
  (is (= {"kid" "parked"} (outcomes (pack)))))

;; =============================================================================
;; The size of the answer (P6, P8)
;; =============================================================================

(deftest the-whole-answer-is-bounded
  (let [report "20261222204557-00210d56"
        ids    (mapv #(str "ag1222-builder-" %) (range 25))]
    (testing "25 long completions, whatever the script"
      (doseq [words [long-text (str/join " " (repeat 300 "ошибка сервера")) (str/join (repeat 1500 "🐝"))]]
        (fresh-host
         (fn []
           (doseq [id ids]
             (row! id "lead" :slave/kanban-task-id "20261222194218-731059a4")
             (shout! 1 id :completed (str words " REPORT: " report) :run-id (str "run-" id)))
           (let [answer (pack)
                 shown  (line answer (first (:landed answer)))]
             (is (<= (::size answer) 12000))
             (is (= 25 (count (:children answer))))
             (is (str/includes? shown report))
             (is (= shown (String. (.getBytes ^String shown "UTF-8") "UTF-8")) "no letter is cut in half"))))))
    (testing "and 20 more long senses of each"
      (doseq [i (range 20), id ids] (shout! 0 id :error (str i long-text) :run-id (str "run-" i id)))
      (let [answer (pack)]
        (is (<= (::size answer) 12000))
        (is (= (set ids) (set (map second (re-seq #"(?m)^- (\S+): failed" (:text answer))))))))))

(deftest an-ask-id-is-never-cut
  (let [ask-id "3f0c1a52-7b1d-4d0e-9a55-0123456789ab"]
    (dotimes [i 24] (shout! 1 (str "failed-" i) :error long-text))
    (lease! "pleads" "lead" {:plea {:plea/ask-id ask-id :plea/request {:turns 20 :reason long-text}}})
    (is (str/includes? (line (pack) "pleads") (str "asks for 20 turns (reply to " ask-id ")")))))

(deftest the-words-of-the-ling-win-over-the-copy-of-the-host
  (shout! 60 "kid" :completed "an older run, REPORT: 20261222000000-aaaaaaaa")
  (shout! 50 "kid" :completed "bb-ling exit — completed variant=completed turns=9 tool-calls=1" :run-id "r1")
  (testing "a run that said nothing itself shows what the host kept of it, not an older run"
    (shout! 5 "kid" :completed "Agent kid completed: The review is done, memory `20261223" :run-id "r2")
    (is (str/includes? (line (pack) "kid") ": The review is done")))
  (testing "its own shout is whole, the copy was cut by the host"
    (shout! 4 "kid2" :completed "Done. REPORT: 20261222204557-00210d56")
    (shout! 3 "kid2" :completed "Agent kid2 completed: Done. The report is memory `20261222" :run-id "r3")
    (is (str/includes? (line (pack) "kid2") "REPORT: 20261222204557-00210d56"))))

;; =============================================================================
;; Whose child a ling is (N2, P9)
;; =============================================================================

(deftest the-pack-follows-the-named-parent-and-says-so
  (row! "kid" "coordinator:eeee1111" :slave/spawned-by "coordinator:ffff2222")
  (is (= {"kid" "unknown"} (outcomes (pack "coordinator:eeee1111"))))
  (let [answer (pack "coordinator:ffff2222")]
    (is (= {} (outcomes answer)))
    (is (str/includes? (:text answer) "follows the parent a spawn names"))
    (is (str/includes? (:text answer) "under another parent than coordinator:ffff2222 is not in it")))
  (is (str/includes? (:summary (first (filter #(= "pack" (:verb %)) tool/verbs))) "named you as the parent")))

(deftest a-running-child-of-an-ended-parent-goes-to-the-nearest-living-ancestor
  (row! "lead" "coordinator:ab12cd34")
  (shout! 5 "kid" :error "provider 500")
  (shout! 5 "kid2" :error "provider 500" :parent "kid")
  (lease! "grandkid" "kid2")
  (shout! 4 "done" :completed "merged" :parent "kid")
  (let [answer (pack)]
    (is (= {"kid" "failed" "grandkid" "running"} (outcomes answer)) "what ended below kid was for kid")
    (is (str/includes? (line answer "grandkid") "child of kid2 (failed)")))
  (testing "while the lead runs, the coordinator does not see it"
    (lease! "lead" "coordinator:ab12cd34")
    (is (= {"lead" "running"} (outcomes (pack "coordinator:ab12cd34")))))
  (testing "while its parent runs, only the parent sees it"
    (lease! "kid2" "kid")
    (is (= #{"kid" "kid2"} (set (keys (outcomes (pack))))))
    (is (= {"grandkid" "running"} (outcomes (pack "kid2"))))))

(deftest a-caller-reads-its-own-pack-only
  (row! "lead" "coordinator:ab12cd34")
  (row! "kid" "lead")
  (is (= {"lead" "unknown"} (outcomes (pack "coordinator:ab12cd34-hive"))))
  (binding [caller/*ling-id* "kid"]
    (is (= {} (outcomes (pack "lead"))) "a ling cannot name another caller"))
  (let [answer (pack nil)]
    (is (::error? answer))
    (is (str/includes? (:error answer) "names no caller"))))

;; =============================================================================
;; Kills, cards and the spawn queue (N4, N7)
;; =============================================================================

(deftest a-kill-shows-without-a-finished-run-and-without-a-row
  (shout! 2 "oauth" :progress "turn 3")
  (state/note! *ears* {:agent-id "oauth" :event-type :aborted :message "agent kill: aborted"})
  (testing "cleaning up a ling that had completed is no kill"
    (shout! 2 "done" :completed "merged")
    (state/note! *ears* {:agent-id "done" :event-type :aborted :message "agent kill: aborted"}))
  (is (= {"oauth" "killed" "done" "completed"} (outcomes (pack)))))

(deftest what-the-host-says-about-a-ling-is-no-sign-of-life
  (let [time-out! (fn [minutes agent]
                    (let [data (ask/ask-timeout-shout (str "ask-" agent) {:question "drop?" :parent-id "lead"} 300000)]
                      (apply shout! minutes agent :blocked (:message data) (mapcat identity data))))]
    (shout! 6 "killed" :ask "drop?" :ask-id "ask-killed")
    (reset! clock (- (System/currentTimeMillis) (* 4 minute)))
    (state/note! *ears* {:agent-id "killed" :event-type :aborted :message "agent kill: aborted"})
    (time-out! 1 "killed")
    (shout! 25 "silent" :progress "turn 5")
    (time-out! 1 "silent")
    (time-out! 1 "unheard"))
  (shout! 9 "failed" :error "provider 500" :run-id "r1")
  (shout! 2 "failed" :commit "feat/x abc1234 merge staging")
  (shout! 9 "done" :completed "merged" :run-id "r1")
  (shout! 2 "done" :worktree-collision "two lings in /w")
  (let [answer (pack)]
    (is (= {"killed" "killed" "silent" "running" "unheard" "unknown" "failed" "failed" "done" "completed"}
           (outcomes answer)))
    (is (str/includes? (line answer "silent") "silent for 25 min"))))

(deftest a-blocked-child-says-why
  (doseq [id ["stuck" "moved" "gone"]]
    (shout! 40 id :blocked "no access to the repo"))
  (run! #(lease! % "lead") ["stuck" "moved"])
  (shout! 1 "moved" :progress "turn 4")
  (let [answer (pack)]
    (is (= {"stuck" "running" "moved" "running" "gone" "unknown"} (outcomes answer)))
    (is (re-find #"blocked, silent for 40 min.*no access to the repo" (line answer "stuck")))
    (is (not (str/includes? (line answer "moved") "no access")))
    (is (str/includes? (line answer "gone") "no access to the repo"))))

(deftest a-dead-registry-row-is-a-fact-and-decides-nothing
  (doseq [id ["works" "leased" "done" "mute"]]
    (row! id "lead" :slave/status :zombie :slave/alive? false))
  (row! "idle" "lead" :slave/status :idle)
  (shout! 5 "works" :progress "turn 3")
  (shout! 5 "idle" :progress "turn 3")
  (shout! 5 "done" :completed "merged")
  (lease! "leased" "lead")
  (let [answer (pack)
        dead?  #(str/includes? (line answer %) "the registry holds it for dead (zombie)")]
    (is (= {"works" "running" "idle" "running" "leased" "running" "done" "completed" "mute" "unknown"}
           (outcomes answer)))
    (is (= {"works" true "leased" true "mute" true "idle" false "done" false}
           (into {} (map (juxt identity dead?)) ["works" "leased" "mute" "idle" "done"])))))

(deftest the-card-of-a-child-shows
  (row! "by-row" "lead" :slave/kanban-task-id "20261222194218-731059a4")
  (shout! 1 "by-sense" :completed "merged" :kanban-task-id "20261222194217-6f1bd5dc")
  (let [answer (pack)]
    (is (str/includes? (line answer "by-row") "card 20261222194218-731059a4"))
    (is (str/includes? (line answer "by-sense") "card 20261222194217-6f1bd5dc"))
    (is (= #{"20261222194218-731059a4" "20261222194217-6f1bd5dc"} (set (map :card (:children answer)))))))

(deftest a-queued-spawn-has-not-started
  (with-redefs [wip-queue/asked-children (constantly [{:id "waits" :parent "lead"} {:id "starts" :parent "lead"}
                                                      {:id "other" :parent "peer"}])
                wip-queue/waiting-rows   (constantly [{:name "waits" :place 2 :waiting-s 185}])]
    (let [answer (pack)]
      (is (= {"waits" "never-started" "starts" "never-started"} (outcomes answer)))
      (is (= ["starts" "waits"] (sort (:open answer))) "it starts by itself, so it blocks nothing")
      (is (str/includes? (line answer "waits") "waits in the spawn queue at place 2 for 3 min"))
      (is (str/includes? (line answer "starts") "is starting from the spawn queue")))))

(deftest a-spawn-in-the-queue-runs-only-when-it-holds-a-lease
  (with-redefs [wip-queue/asked-children (constantly [{:id "waits" :parent "lead"} {:id "leased" :parent "lead"}
                                                      {:id "again" :parent "lead"}])
                wip-queue/waiting-rows   (constantly [{:name "waits" :place 1 :waiting-s 185}])]
    (shout! 20 "again" :error "provider 500")
    (doseq [id ["waits" "leased"]]
      (shout! 1 id :progress "The queued spawn keeps its place and is tried again: heap full" :deliberate? true))
    (lease! "leased" "lead")
    (let [answer (pack)]
      (is (= {"waits" "never-started" "leased" "running" "again" "never-started"} (outcomes answer)))
      (is (str/includes? (line answer "waits") "waits in the spawn queue at place 1"))
      (is (str/includes? (line answer "again") "earlier: failed")))))

;; =============================================================================
;; Which source wins, and what is read (P12)
;; =============================================================================

(deftest the-surest-source-names-the-parent
  (are [parent sources] (do (fresh-host #(do (sources) (is (= {"kid" parent}
                                                             (into {} (for [p ["a" "b"] [k _] (outcomes (pack p))] [k p])))))) true)
    "a" #(do (row! "kid" "a") (finished/own! "kid" "b"))
    "a" #(do (finished/own! "kid" "a") (shout! 1 "kid" :completed "merged" :parent "b"))
    "a" #(do (lease! "kid" "a") (row! "kid" "b"))
    "a" #(do (finished/own! "kid" "a") (finished/record! "kid" {:run-id "r" :termination :completed :parent-id "b"}))))

(deftest every-sense-is-read-whatever-the-caller-tuned
  (tool/handle-ss {:command "ss tune" :_caller_id "lead" :classes ["ask"]})
  (state/tune! *ears* {:receptor/classes #{:sense/ask}})
  (dotimes [i 30] (shout! 1 (str "kid" i) :completed "merged"))
  (let [before (state/consumer-cursors *ears*)
        answer (pack)]
    (is (= 30 (count (:landed answer))))
    (is (= (:children answer) (:children (pack))))
    (is (= before (state/consumer-cursors *ears*)) "nothing is consumed")))
