(ns hive-agent.loop.chat-point-test
  "Chat points: a run that ran out is resumable, branchable and replayable.

   Raw writes behind the chat-point store's back (re-stamping a run, seeding
   a legacy database) go through the test-support store stub, never the
   engine directly (NO-VENDOR-IN-TESTS)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.chat-point.datahike :as cpd]
            [hive-agent.config :as config]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.transcript.mcp-tools :as tt]
            [hive-agent.test-support.mem-store :as ms]
            [clojure.edn :as edn])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- tool-call [id]
  {:tool_calls [{:id id :type "function" :function {:name "nope" :arguments "{}"}}]})

(defn- u [s] {:role "user" :content s})
(defn- a [s] {:role "assistant" :content s})
(defn- a-tool [id] {:role "assistant" :tool_calls [{:id id :type "function" :function {:name "x" :arguments "{}"}}]})
(defn- t [id s] {:role "tool" :tool_call_id id :content s})

(defrecord CapturingProvider [script calls]
  proto/ILLMProvider
  (chat-completion [_ params]
    (swap! calls conj (:messages params))
    (let [[head & tail] @script]
      (reset! script (vec tail))
      (or head {:role "assistant" :content "done"})))
  (chat-completion-stream [_ _] (throw (ex-info "no streaming" {}))))

(defn- capturing [script] (->CapturingProvider (atom (vec script)) (atom [])))

;; =============================================================================
;; Pure: lineage, cuts, consistency
;; =============================================================================

(deftest a-branch-shares-its-parents-prefix-and-nothing-after-the-cut
  (let [s (cp/memory-store)]
    (cp/put-run! s {:run/id "root" :run/task "t"})
    (cp/append-messages! s "root" (cp/stamp 0 1 [(u "task") (a "one")]))
    (cp/append-messages! s "root" (cp/stamp 2 2 [(u "more") (a "two")]))
    (cp/put-run! s {:run/id "kid" :run/parent {:run-id "root" :seq 1 :turn 1}})
    (cp/append-messages! s "kid" (cp/stamp 2 2 [(u "other") (a "branch")]))
    (is (= ["task" "one" "more" "two"] (map :content (cp/history s "root"))))
    (is (= ["task" "one" "other" "branch"] (map :content (cp/history s "kid")))
        "the child sees the parent up to its cut, then its own messages")
    (is (= ["task" "one"] (map :content (cp/history s "root" {:turn 1}))))
    (is (= {:run-id "kid" :seq 3 :turn 2} (cp/tip s "kid")))
    (testing "a second put never moves a run's parent"
      (cp/put-run! s {:run/id "kid" :run/parent {:run-id "root" :seq 3}})
      (is (= 1 (get-in (cp/get-run s "kid") [:run/parent :seq]))))))

(deftest a-cut-never-lands-on-an-unanswered-tool-call
  (is (= 2 (cp/consistent-prefix-length [(u "task") (a "ok") (a-tool "c1")])))
  (is (= 4 (cp/consistent-prefix-length [(u "task") (a-tool "c1") (t "c1" "r") (a "ok")])))
  (is (= 1 (cp/consistent-prefix-length
            [(u "task") {:role "assistant" :tool_calls [{:id "c1"} {:id "c2"}]} (t "c1" "r")]))
      "one of two calls answered is still unanswered"))

(deftest seed-appends-the-resume-notice-or-the-branch-prompt
  (let [s (cp/memory-store)]
    (cp/put-run! s {:run/id "r"})
    (cp/append-messages! s "r" (cp/stamp 0 1 [(u "task") (a-tool "c1") (t "c1" "r1")]))
    (cp/append-messages! s "r" (cp/stamp 3 2 [(a-tool "c2")]))
    (let [resume (cp/seed s {:run-id "r" :turns 10})]
      (is (= {:run-id "r" :seq 2 :turn 1} (:parent resume))
          "the dangling call at seq 3 is trimmed away")
      (is (= 3 (:next-seq resume)))
      (is (re-find #"\[RESUMED\]" (:content (peek (:history resume)))))
      (is (= 1 (count (:pending resume)))))
    (let [branch (cp/seed s {:run-id "r" :at {:turn 1} :prompt "try another way"})]
      (is (= "try another way" (:content (peek (:history branch)))))
      (is (not-any? #(re-find #"RESUMED" (str (:content %))) (:history branch))))))

(deftest continue-from-shifts-the-lease-past-the-spent-turns
  (let [b (budget/continue-from (budget/initial {:max-turns 5}) 12)]
    (is (= 17 (budget/limit b)))
    (is (= 5 (budget/remaining b)))
    (is (= 32 (:hard-cap b)) "the hard cap is per lease, not per conversation")))

;; =============================================================================
;; The real loop: run out, resume, branch, replay
;; =============================================================================

(defn- run! [provider cfg]
  (let [loop ((bba/make-bb-loop-factory {:provider provider}) "ling-cp-test" cfg)]
    (agentic/start! loop {})
    (agentic/collect-response! loop {:timeout-ms 20000})))

(deftest a-run-that-ran-out-resumes-where-it-stopped
  (let [store (cp/memory-store)
        r1    (run! (bbp/->echo [(tool-call "c1") (tool-call "c2") {:content "half done"}])
                    {:task "do the thing" :turn-budget {:initial 2} :chat-point-store store})
        rid   (get-in r1 [:chat-point :run-id])]
    (testing "the truncated run says it can be continued, and from where"
      (is (= :outcome/max-turns (:outcome-variant r1)))
      (is (true? (get-in r1 [:chat-point :resumable?])))
      (is (= 3 (get-in r1 [:chat-point :tip :turn]))))
    (let [p    (capturing [{:content "finished"}])
          r2   (run! p {:task "do the thing" :turn-budget {:initial 10} :chat-point-store store
                        :resume {:run-id rid :reason "lease ran out"}})
          seen (first @(:calls p))]
      (testing "the continuation starts from the whole conversation, not the task"
        (is (= "do the thing" (:content (first seen))))
        (is (some #(= "c2" (:tool_call_id %)) seen) "tool results come back verbatim, ids included")
        (is (re-find #"\[RESUMED\].*lease ran out" (:content (peek seen)))))
      (testing "it completes, counting on from the parent's turns under a fresh lease"
        (is (= :outcome/completed (:outcome-variant r2)))
        (is (= 4 (:turns r2)))
        (is (= 13 (get-in r2 [:budget :granted])))
        (is (false? (get-in r2 [:chat-point :resumable?])))
        (is (= rid (get-in r2 [:chat-point :parent :run-id])))))))

(deftest a-branch-from-an-earlier-point-asks-something-new
  (let [store (cp/memory-store)
        r1    (run! (bbp/->echo [(tool-call "c1") (tool-call "c2") {:content "x"}])
                    {:task "explore" :turn-budget {:initial 2} :chat-point-store store})
        rid   (get-in r1 [:chat-point :run-id])
        p     (capturing [{:content "answer B"}])
        r2    (run! p {:task "explore" :chat-point-store store
                       :resume {:run-id rid :at {:turn 1} :prompt "take route B"}})
        seen  (first @(:calls p))]
    (is (= "take route B" (:content (peek seen))))
    (is (not-any? #(= "c2" (:tool_call_id %)) seen) "nothing after the cut leaks into the branch")
    (is (= "answer B" (:result r2)))
    (testing "both runs stay readable: the branch is a new run, the parent is untouched"
      (is (= (cp/tip store rid) (get-in r1 [:chat-point :tip])))
      (is (= "answer B" (:content (peek (cp/history store (get-in r2 [:chat-point :run-id])))))))))

(deftest a-recorded-run-replays-through-the-real-kernel-without-a-model
  (let [store (cp/memory-store)
        r1    (run! (bbp/->echo [(tool-call "c1") {:content "the answer"}])
                    {:task "q" :chat-point-store store})
        msgs  (cp/history store (get-in r1 [:chat-point :run-id]))
        {:keys [responses tool-batches]} (cp/replay-script msgs)
        llm-fn (bbp/provider->llm-fn (bbp/->echo responses) {}
                                     (cp/replay-tool-executor tool-batches) {})
        replay (outcomes/outcome->result-map
                (bb-ling/run-bb-ling {:task "q" :llm-fn llm-fn :max-turns 10}))]
    (is (= (:turns r1) (:turns replay)))
    (is (= "the answer" (:result replay)))))

(deftest opting-out-records-nothing
  (let [store (cp/memory-store)
        r     (run! (bbp/->echo [{:content "hi"}])
                    {:task "q" :chat-point-store store :chat-points? false})]
    (is (nil? (:chat-point r)))
    (is (empty? (cp/list-runs store)))))

(deftest a-run-names-its-card-and-its-parent-in-its-meta
  (testing "run-meta: the card and the parent only when the config has them"
    (is (= {:agent-id "a" :project-id "p" :model "m"}
           (bba/run-meta {:agent-id "a" :project-id "p" :model "m"}))
        "a run without a card records exactly what it did before")
    (is (= {:agent-id "a" :project-id "p" :model "m"
            :kanban-task-id "20261206143627-3ea451b0" :parent-id "coordinator:b453dc4c"}
           (bba/run-meta {:agent-id "a" :project-id "p" :model "m"
                          :kanban-task-id "20261206143627-3ea451b0"
                          :parent-id "coordinator:b453dc4c" :task "ignored"}))))
  (testing "a real run records them in chat.run/meta"
    (let [store (cp/memory-store)
          r     (run! (bbp/->echo [{:content "hi"}])
                      {:task "q" :chat-point-store store
                       :kanban-task-id "20261206143627-3ea451b0"
                       :parent-id "coordinator:b453dc4c"})
          meta  (:run/meta (cp/get-run store (get-in r [:chat-point :run-id])))]
      (is (= "20261206143627-3ea451b0" (:kanban-task-id meta)))
      (is (= "coordinator:b453dc4c" (:parent-id meta)))
      (is (= "ling-cp-test" (:agent-id meta)))
      (is (number? (:created meta)))))
  (testing "a run without them records no such keys"
    (let [store (cp/memory-store)
          r     (run! (bbp/->echo [{:content "hi"}]) {:task "q" :chat-point-store store})
          meta  (:run/meta (cp/get-run store (get-in r [:chat-point :run-id])))]
      (is (not (contains? meta :kanban-task-id)))
      (is (not (contains? meta :parent-id))))))

(deftest an-old-run-without-the-card-keys-still-reads
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [store (cpd/open-store {:dir (str (Files/createTempDirectory "chat-points" (make-array FileAttribute 0)))})]
      (cp/put-run! store {:run/id "old" :run/meta {:agent-id "a" :model "m" :created 1}})
      (cp/put-run! store {:run/id "new" :run/meta {:agent-id "a" :model "m" :created 2
                                                   :kanban-task-id "20261206143627-3ea451b0"
                                                   :parent-id "coordinator:b453dc4c"}})
      (is (= {:agent-id "a" :model "m" :created 1} (:run/meta (cp/get-run store "old"))))
      (is (= "20261206143627-3ea451b0" (get-in (cp/get-run store "new") [:run/meta :kanban-task-id])))
      (let [rows (:runs (edn/read-string
                         (:text (with-redefs [config/resolve-chat-point-store (constantly store)]
                                  (tt/handle-transcript {:command "runs"})))))]
        (is (= #{"old" "new"} (set (map :run-id rows))))
        (is (= "coordinator:b453dc4c"
               (:parent-id (:meta (first (filter #(= "new" (:run-id %)) rows))))))))))

(deftest the-transcript-tool-lists-runs-and-shows-branch-points
  (let [r    (run! (bbp/->echo [(tool-call "c1") {:content "the answer"}]) {:task "tool-visible"})
        rid  (get-in r [:chat-point :run-id])
        runs (edn/read-string (:text (tt/handle-transcript {:command "runs" :limit 500})))
        one  (edn/read-string (:text (tt/handle-transcript {:command "run" :run_id rid})))]
    (is (some #(= rid (:run-id %)) (:runs runs)) "a spawn with no store named records to the default")
    (is (= ["user" "assistant" "tool" "user" "assistant"] (mapv :role (:messages one)))
        "this run names no model, so its window is unknown and it is told so after the tool result")
    (is (= ["nope"] (:tool-calls (second (:messages one)))))
    (is (= (get-in r [:chat-point :tip]) (:tip one)))
    (is (true? (:isError (tt/handle-transcript {:command "run"}))))))

;; =============================================================================
;; Datahike: durable, lossless, and as-of readable
;; =============================================================================

(deftest datahike-store-is-lossless-and-keeps-every-branch-point
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir   (str (Files/createTempDirectory "chat-points" (make-array FileAttribute 0)))
          store (cpd/open-store {:dir dir})
          big   (apply str (repeat 12000 "x"))]
      (cp/put-run! store {:run/id "r" :run/task "t" :run/meta {:model "m"}})
      (cp/append-messages! store "r" (cp/stamp 0 1 [(u big) (a-tool "c1") (t "c1" "r1")]))
      (is (= big (:content (first (cp/history store "r")))) "no 10k cap: this goes back to a model")
      (is (= "c1" (:tool_call_id (nth (cp/history store "r") 2))))
      (is (= {:model "m"} (:run/meta (cp/get-run store "r"))))
      (cp/put-run! store {:run/id "b" :run/parent {:run-id "r" :seq 0 :turn 1}})
      (cp/append-messages! store "b" (cp/stamp 1 2 [(u "branch")]))
      (is (= [big "branch"] (map :content (cp/history store "b"))))
      (testing "reopening the directory finds the same runs"
        (let [again (cpd/open-store {:dir dir})]
          (is (= #{"r" "b"} (set (map :run/id (cp/list-runs again))))))))))

(deftest a-store-directory-with-no-database-is-moved-aside-and-recreated
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir     (str (Files/createTempDirectory "chat-points" (make-array FileAttribute 0)))
          orphan  (java.io.File. (str dir "/datahike"))
          segment (java.io.File. orphan "segment.ksv")
          _       (.mkdirs orphan)
          _       (spit segment "orphan bytes")
          store   (cpd/open-store {:dir dir})
          aside   (filterv #(.startsWith (.getName ^java.io.File %) "datahike.orphan-")
                           (.listFiles (java.io.File. dir)))]
      (cp/put-run! store {:run/id "fresh"})
      (is (= ["fresh"] (map :run/id (cp/list-runs store))) "the store is writable again")
      (is (= 1 (count aside)))
      (is (= "orphan bytes" (slurp (java.io.File. ^java.io.File (first aside) "segment.ksv")))
          "the orphan's bytes survive the move")
      (testing "a real database is never moved"
        (let [again (cpd/open-store {:dir dir})]
          (is (= ["fresh"] (map :run/id (cp/list-runs again))))
          (is (= 1 (count (filterv #(.startsWith (.getName ^java.io.File %) "datahike.orphan-")
                                   (.listFiles (java.io.File. dir)))))))))))

;; =============================================================================
;; Space: retention, blobs, garbage collection
;; =============================================================================

(deftest retention-prunes-idle-runs-but-never-a-kept-runs-ancestors
  (let [runs [{:run/id "root"} {:run/id "mid" :run/parent {:run-id "root" :seq 1}}
              {:run/id "tip" :run/parent {:run-id "mid" :seq 2}}
              {:run/id "old"} {:run/id "unstamped"}]
        seen {"root" 10 "mid" 10 "tip" 500 "old" 10}]
    (is (= #{"old"} (cp/prunable-run-ids runs seen 100))
        "tip is fresh, so mid and root stay; an unstamped run is never pruned")
    (is (= #{"root" "mid" "tip" "old"} (cp/prunable-run-ids runs seen 1000)))
    (is (= #{} (cp/prunable-run-ids runs seen 0)))))

(defn- tmp-dir [] (str (Files/createTempDirectory "chat-points" (make-array FileAttribute 0))))

(defn- blob-count [dir]
  (count (filter #(and (.isFile ^java.io.File %) (.endsWith (.getName ^java.io.File %) ".edn.gz"))
                 (file-seq (java.io.File. (str dir "/blobs"))))))

(deftest large-messages-live-in-blobs-and-maintenance-reclaims-space
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          store (cpd/open-store {:dir dir :maintenance-interval-ms nil :blob-threshold 100})
          big   (apply str (repeat 5000 "z"))
          day   (* 24 60 60 1000)]
      (is (nil? (:maintenance store)) "no schedule when the interval is nil")
      (cp/put-run! store {:run/id "keep"})
      (cp/put-run! store {:run/id "drop"})
      (cp/append-messages! store "keep" (cp/stamp 0 1 [(u big) (a "small")]))
      (cp/append-messages! store "drop" (cp/stamp 0 1 [(u (str big "!"))]))
      (is (= 2 (blob-count dir)) "each large message is one blob")
      (is (= [big "small"] (map :content (cp/history store "keep"))) "blobs read back verbatim")
      (testing "nothing is pruned while every run is fresh"
        (is (= 0 (:pruned-runs (cpd/maintain! store {:gc-min-age-ms 0 :blob-min-age-ms 0}))))
        (is (= 2 (blob-count dir))))
      (testing "a run idle past retention goes, with its messages and blob"
        (cp/append-messages! store "keep" (cp/stamp 2 2 [(a "later")]))
        (let [later (+ (System/currentTimeMillis) (* 20 day))]
          ;; age "drop" only: re-stamp "keep" in the future
          (ms/transact! (:conn store)
                        [{:chat.run/id "keep" :chat.run/updated-at later}])
          (let [r (cpd/maintain! store {:now later :retention-days 14 :gc-min-age-ms 0 :blob-min-age-ms 0})]
            (is (= 1 (:pruned-runs r)))
            (is (= 1 (:pruned-messages r)))
            (is (= 1 (:blobs-removed r)))
            (is (pos? (:gc-removed r)) "superseded index nodes are collected")))
        (is (= ["keep"] (map :run/id (cp/list-runs store))))
        (is (= 1 (blob-count dir)))
        (is (= [big "small" "later"] (map :content (cp/history store "keep"))))))))

(deftest a-store-created-with-history-still-opens
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          path  (str dir "/datahike")
          old   ((requiring-resolve 'hive-agent.loop.transcript.layout/datahike-file-cfg)
                 (str "chat-points:" path) path)
          _     (ms/create! old)
          store (cpd/open-store {:dir dir :maintenance-interval-ms nil})]
      (cp/put-run! store {:run/id "legacy"})
      (cp/append-messages! store "legacy" (cp/stamp 0 1 [(u "hi")]))
      (is (= ["hi"] (map :content (cp/history store "legacy"))))
      (is (= 0 (:pruned-runs (cpd/maintain! store {:gc-min-age-ms 0}))))
      (testing "a second open in the same JVM reuses the history setting"
        (let [again (cpd/open-store {:dir dir})]
          (is (= ["legacy"] (map :run/id (cp/list-runs again))))))
      (testing "with history, a pruned run's blob stays: as-of still reads it"
        (let [big   (apply str (repeat 5000 "h"))
              later (+ (System/currentTimeMillis) (* 30 24 60 60 1000))]
          (cp/put-run! store {:run/id "old"})
          (cp/append-messages! store "old" (cp/stamp 0 1 [(u big)]))
          (ms/transact! (:conn store)
                        [{:chat.run/id "legacy" :chat.run/updated-at later}])
          (let [before (java.util.Date.)
                r      (cpd/maintain! store {:now later :retention-days 14
                                             :gc-min-age-ms (* 365 24 60 60 1000) :blob-min-age-ms 0})]
            (is (= 1 (:pruned-runs r)))
            (is (= 0 (:blobs-removed r)))
            (is (= [big] (map :content (cp/history (cpd/as-of-store store before) "old"))))))))))

(deftest as-of-on-a-store-without-history-reads-the-current-state
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [store (cpd/open-store {:dir (tmp-dir)})]
      (cp/put-run! store {:run/id "now"})
      (is (= ["now"] (map :run/id (cp/list-runs (cpd/as-of-store store (java.util.Date.)))))))))

(def ^:private day (* 24 60 60 1000))

(defn- set-active! [store run-id at-ms]
  (ms/transact! (:conn store)
                [{:chat.run/id run-id :chat.run/updated-at at-ms}]))

(deftest maintenance-keeps-lineage-shared-blobs-and-young-temp-files
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          store (cpd/open-store {:dir dir :blob-threshold 100})
          big   (apply str (repeat 3000 "s"))
          now   (System/currentTimeMillis)
          later (+ now (* 30 day))
          sub   (java.io.File. (str dir "/blobs/zz"))
          _     (.mkdirs sub)
          old   (doto (java.io.File. sub "blob1.tmp") (spit "x") (.setLastModified (- later (* 10 60 60 1000))))
          young (doto (java.io.File. sub "blob2.tmp") (spit "x") (.setLastModified later))]
      (is (nil? (:maintenance store)) "scheduling is opt-in")
      (cp/put-run! store {:run/id "root"})
      (cp/put-run! store {:run/id "kid" :run/parent {:run-id "root" :seq 0}})
      (cp/put-run! store {:run/id "twin"})
      (cp/put-run! store {:run/id "dup"})
      (cp/append-messages! store "root" (cp/stamp 0 1 [(u "r")]))
      (cp/append-messages! store "twin" (cp/stamp 0 1 [(u big)]))
      (cp/append-messages! store "dup" (cp/stamp 0 1 [(u big)]))
      (is (= 1 (blob-count dir)) "identical content is one blob")
      (ms/transact! (:conn store) [{:chat.run/id "legacy"}])
      (testing "retention-days 0 keeps every run"
        (is (= 0 (:pruned-runs (cpd/maintain! store {:now later :retention-days 0 :gc-min-age-ms 0
                                                  :blob-min-age-ms (* 365 day)})))))
      (doseq [r ["kid" "twin" "legacy"]] (set-active! store r later))
      (let [res (cpd/maintain! store {:now later :retention-days 14 :gc-min-age-ms 0
                                      :blob-min-age-ms (* 60 60 1000)})]
        (is (= 1 (:pruned-runs res)) "only dup: root is kid's ancestor")
        (is (= 1 (:blobs-removed res)) "the old temp file, never the shared blob"))
      (is (= #{"root" "kid" "twin" "legacy"} (set (map :run/id (cp/list-runs store)))))
      (is (= [big] (map :content (cp/history store "twin"))) "the shared blob survives")
      (is (= 1 (blob-count dir)))
      (is (not (.exists old)))
      (is (.exists young)))))

(deftest unstamped-runs-are-stamped-not-pruned
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [store (cpd/open-store {:dir (tmp-dir)})]
      (ms/transact! (:conn store) [{:chat.run/id "bare"}])
      (let [r (cpd/maintain! store {:gc-min-age-ms 0})]
        (is (= 1 (:stamped r)))
        (is (= 0 (:pruned-runs r))))
      (is (= ["bare"] (map :run/id (cp/list-runs store)))))))

(deftest a-scheduled-pass-skips-while-another-holds-the-store
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir     (tmp-dir)
          store   (cpd/open-store {:dir dir})
          entered (promise)
          release (promise)
          holder  (future (#'cpd/call-locked dir false
                                             (fn [] (deliver entered true) @release :held)))]
      @entered
      (is (= {:skipped :busy} (cpd/maintain! store {:try-lock? true :gc-min-age-ms 0}))
          "a scheduled pass never waits on a writer")
      (deliver release true)
      (is (= :held @holder))
      (is (number? (:pruned-runs (cpd/maintain! store {:try-lock? true :gc-min-age-ms 0})))
          "free again once the holder is done"))))

(deftest retention-days-config-is-parsed-and-bounded
  (let [with-cfg (fn [v] (with-redefs [config/config-edn-value (fn [_] v)]
                           (config/resolve-chat-point-retention-days)))]
    (is (= 30 (with-cfg "30")) "a numeric string in config.edn is honoured")
    (is (= 7 (with-cfg 7)))
    (is (nil? (with-cfg 0)) "0 keeps every run")
    (is (nil? (with-cfg -3)))
    (is (= 14 (with-cfg 14.9)) "not an integer: the default")
    (is (= 14 (with-cfg 1e30)) "out of range: the default, never a throw")
    (is (= 14 (with-cfg :junk)))))
