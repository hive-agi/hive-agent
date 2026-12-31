(ns hive-agent.sixth-sense.liveness-test
  "Spawn liveness against STUB ports (see liveness-rig). No thread: tests
   drive `tick!`."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-agent.sixth-sense.liveness-probe :as probe]
            [hive-agent.sixth-sense.liveness-rig :as rig
             :refer [rig spawn! advance! senses ->StubSpawns ->StubEvidence]]
            [hive-agent.sixth-sense.mcp-tool :as mcp-tool]
            [hive-agent.sixth-sense.state :as state]
            [hive-agent.events.dispatch :as events]
            [hive-agent.sixth-sense.api :as api]))


(deftest a-silent-ling-yields-exactly-one-never-started-sense
  (let [r (rig)]
    (spawn! r "l1" 2000)
    (liveness/tick! (:src r))
    (advance! r 89999)
    (is (empty? (liveness/tick! (:src r))) "inside the window")
    (advance! r 1001)
    (liveness/tick! (:src r))
    (advance! r 60000)
    (liveness/tick! (:src r))
    (let [[sense :as ss] (senses r)]
      (is (= 1 (count ss)))
      (is (= :sense/never-started (:sense/class sense)))
      (is (= "l1" (:sense/agent sense)))
      (is (= "coord-1" (:sense/parent sense)))
      (is (= "hive" (:sense/project sense)))
      (is (str/includes? (:sense/text sense) "/work/repo"))
      (is (str/includes? (:sense/text sense) "coord-1")))))

(deftest a-registry-entry-with-no-parent-is-nobodys-ling
  ;; coordinators and the stale entries a host restart restores register
  ;; without a parent; reporting them filled 72% of the live sense log
  (let [r (rig)]
    (swap! (:spawns* r) conj
           {:agent "coordinator:65980" :parent nil :cwd nil :project nil :spawned-at 2000}
           {:agent "stale-ling" :parent " " :cwd "/tmp/project" :project "hive" :spawned-at 2000})
    (spawn! r "l1" 2000)
    (liveness/tick! (:src r))
    (advance! r 100000)
    (liveness/tick! (:src r))
    (advance! r 100000)
    (liveness/tick! (:src r))
    (is (= ["l1"] (mapv :sense/agent (senses r))) "only the ling that names its parent")
    (is (true? (liveness/reportable? {:parent "coord-1"})))
    (is (false? (liveness/reportable? {:parent nil})))))

(deftest a-spawn-that-gains-its-parent-late-is-still-reported
  ;; the registry may name the parent a tick after it names the agent
  (let [r (rig)]
    (swap! (:spawns* r) conj {:agent "l1" :parent nil :cwd "/work/repo" :project "hive" :spawned-at 2000})
    (liveness/tick! (:src r))
    (reset! (:spawns* r) [{:agent "l1" :parent "coord-1" :cwd "/work/repo" :project "hive" :spawned-at 2000}])
    (advance! r 100000)
    (liveness/tick! (:src r))
    (is (= [["l1" "coord-1"]] (mapv (juxt :sense/agent :sense/parent) (senses r))))))

(deftest a-parent-named-after-the-window-is-reported-once-and-erases-nothing
  (let [r (rig)]
    (swap! (:spawns* r) conj {:agent "l1" :parent nil :cwd "/work/repo" :project "hive" :spawned-at 2000})
    (liveness/tick! (:src r))
    (advance! r 100000)
    (is (empty? (liveness/tick! (:src r))) "overdue with nobody to tell: orphaned, not spent")
    (is (= :orphaned (get-in @(:watch* (:src r)) ["l1" :state])))
    (reset! (:spawns* r) [{:agent "l1" :parent "coord-1" :cwd nil :project nil :spawned-at 2000}])
    (advance! r 5000)
    (liveness/tick! (:src r))
    (advance! r 5000)
    (liveness/tick! (:src r))
    (let [[sense :as ss] (senses r)]
      (is (= 1 (count ss)))
      (is (= ["l1" "coord-1" "hive"] ((juxt :sense/agent :sense/parent :sense/project) sense)))
      (is (str/includes? (:sense/text sense) "/work/repo") "the cwd it knew was not erased by a nil"))))

(deftest any-agent-event-is-a-life-signal
  (doseq [event [{:agent-id "l1" :event-type :started}
                 {:agent_id "l1" :event-type :progress :message "turn 1"}
                 {:agent-id "l1" :tool-name :read-file}]]
    (let [r (rig)]
      (spawn! r "l1" 2000)
      (liveness/tick! (:src r))
      (advance! r 5000)
      ((:fanout! r) event)
      (advance! r 200000)
      (liveness/tick! (:src r))
      (is (empty? @(:emitted r)) (pr-str event)))))

(deftest slow-first-turn-is-life-before-default-deadline
  (is (= 300000 liveness/default-window-ms) "default covers slow catchup")
  (let [r (rig {:window-ms liveness/default-window-ms})]
    (spawn! r "l1" 2000)
    (liveness/tick! (:src r))
    (advance! r 101000)
    (events/emit! [:loop/turn-started {:agent-id "l1" :turn 1}])
    (advance! r 400000)
    (liveness/tick! (:src r))
    (is (empty? @(:emitted r)))
    (collect/detach! (:src r))))

(deftest loop-and-tool-events-are-life-without-hivemind-fanout
  (doseq [kind [:loop/session-started :loop/turn-started :llm/request-started
                :llm/response-received :tools/execution-requested
                :tools/execution-completed]]
    (let [r (rig)]
      (spawn! r "l1" 2000)
      (liveness/tick! (:src r))
      (events/emit! [kind {:agent-id "l1" :turn 1}])
      (advance! r 200000)
      (liveness/tick! (:src r))
      (is (empty? @(:emitted r)) (str kind))
      (collect/detach! (:src r)))))

(deftest only-the-speaking-agent-is-marked-alive
  (let [r (rig)]
    (spawn! r "l1" 2000)
    (spawn! r "l2" 2000)
    (liveness/tick! (:src r))
    (events/emit! [:loop/turn-started {:agent-id "l1" :turn 1}])
    (advance! r 100000)
    (is (= ["l2"] (mapv :agent-id (liveness/tick! (:src r)))))
    (collect/detach! (:src r))))

(deftest a-detached-watch-stops-hearing-loop-events
  (let [r (rig)]
    (spawn! r "l1" 2000)
    (liveness/tick! (:src r))
    (collect/detach! (:src r))
    (events/emit! [:loop/turn-started {:agent-id "l1" :turn 1}])
    (advance! r 100000)
    (is (= ["l1"] (mapv :agent-id (liveness/tick! (:src r)))))))

(deftest delivery-channel-attachment-is-retried-without-losing-loop-life
  (let [r (rig)
        src (:src r)]
    (is (collect/source-attached? src))
    (collect/detach! (:channel src))
    (is (not (collect/source-attached? src)))
    (spawn! r "l1" 2000)
    (events/emit! [:loop/turn-started {:agent-id "l1" :turn 1}])
    (collect/attach! src (fn [shout] (swap! (:emitted r) conj shout)))
    (is (collect/source-attached? src))
    (is (contains? @(:channels r) liveness/life-channel-id))
    (advance! r 100000)
    (is (empty? (liveness/tick! src)))
    (collect/detach! src)))

(deftest a-signal-before-the-registry-read-still-counts
  (let [r (rig)]
    ((:fanout! r) {:agent-id "l1" :event-type :started})
    (spawn! r "l1" 1500)
    (advance! r 200000)
    (liveness/tick! (:src r))
    (is (empty? @(:emitted r)))))

(deftest a-registered-process-is-a-life-signal
  (let [r (rig)]
    (spawn! r "l1" 2000)
    (liveness/tick! (:src r))
    (swap! (:spawns* r) (fn [ss] (mapv #(assoc % :process? true) ss)))
    (advance! r 5000)
    (liveness/tick! (:src r))
    (swap! (:spawns* r) (fn [ss] (mapv #(dissoc % :process?) ss)))
    (advance! r 200000)
    (liveness/tick! (:src r))
    (is (empty? @(:emitted r)))))

(deftest registry-spawn-time-wins-over-row-creation
  (let [src (liveness/registry-spawn-source
             (constantly (constantly [{:slave/id "l1" :slave/created-at (java.util.Date. 10)
                                       :slave/spawned-at 99 :slave/process-pid 7}])))]
    (is (= [{:agent "l1" :parent nil :cwd nil :project nil :pid 7 :spawned-at 99}]
           (liveness/spawns src))
        "the recorded pid is reported, not probed")))

(deftest registry-status-working-is-not-life
  ;; The live case of an earlier bug report: the host registry says
  ;; "working" and alive? true from the moment of spawn; the process died at
  ;; the trust dialog, and the ling never shouted nor called a tool.
  (let [now     (atom 1000)
        slaves  [{:slave/id "test-never-started" :slave/status :working :slave/alive? true
                  :slave/parent "coordinator:1" :slave/cwd "/tmp/untrusted-probe"
                  :slave/project-id "untrusted-probe" :slave/spawned-at 2000
                  :slave/process-pid 424242}]
        s       (state/->sensorium {:clock #(deref now)})
        src     (liveness/liveness-source
                 {:spawn-source (liveness/registry-spawn-source (constantly (constantly slaves)))
                  :alive?       (constantly false)
                  :changes      nil
                  :evidence     (->StubEvidence (atom #{}) (atom []))
                  :channel      (reify collect/IShoutSource (attach! [t _] t) (detach! [t] t))
                  :clock        #(deref now) :window-ms 90000 :tick-ms nil})]
    (collect/attach! src #(state/sense! s %))
    (liveness/tick! src)
    (swap! now + 91001)
    (liveness/tick! src)
    (swap! now + 60000)
    (liveness/tick! src)
    (is (= [[:sense/never-started "test-never-started" "coordinator:1"]]
           (mapv (juxt :sense/class :sense/agent :sense/parent)
                 (:senses (state/drain s nil))))
        "exactly one sense")))

(deftest a-process-claiming-the-agent-is-a-life-signal
  ;; an earlier bug report: a vterm/claude ling has no recorded pid,
  ;; but its claude process carries CLAUDE_SWARM_SLAVE_ID=<agent>.
  (let [r (rig)]
    (spawn! r "he-x" 2000)
    (liveness/tick! (:src r))
    (reset! (:claims* r) #{"he-x"})
    (advance! r 5000)
    (liveness/tick! (:src r))
    (reset! (:claims* r) #{})
    (advance! r 200000)
    (liveness/tick! (:src r))
    (is (empty? @(:emitted r)))))

(deftest an-unclaimed-ling-is-still-reported
  (let [r (rig)]
    (spawn! r "he-x" 2000)
    (reset! (:claims* r) #{"someone-else"})
    (liveness/tick! (:src r))
    (advance! r 100000)
    (is (= ["he-x"] (map :agent-id (liveness/tick! (:src r)))))))

(deftest the-probe-asks-only-about-pending-watches
  (let [r (rig {:start 10000 :initial [{:agent "old" :spawned-at 500}]})]
    (liveness/tick! (:src r))
    (is (empty? @(:probes* r)) "nothing pending, no probe")
    (spawn! r "new" 11000)
    (spawn! r "loud" 11000)
    ((:fanout! r) {:agent-id "loud" :event-type :started})
    (liveness/tick! (:src r))
    (is (= [#{"new"}] @(:probes* r)))
    (reset! (:claims* r) #{"new"})
    (liveness/tick! (:src r))
    (liveness/tick! (:src r))
    (is (= [#{"new"} #{"new"}] @(:probes* r)) "an alive watch is never probed again")))

(deftest a-throwing-probe-leaves-the-watch-pending
  (let [r   (rig)
        src (assoc (:src r) :evidence (reify probe/IProcessEvidence
                                        (claimed [_ _ _] (throw (ex-info "proc gone" {})))))]
    (spawn! r "l1" 2000)
    (liveness/tick! src)
    (advance! r 100000)
    (is (= ["l1"] (map :agent-id (liveness/tick! src))))))

(deftest a-caller-id-with-a-session-suffix-speaks-for-its-agent
  ;; bb-mcp stamps every hive tool call with _caller_id "<slave-id>:<session>".
  (let [r (rig)]
    (spawn! r "he-x" 2000)
    (liveness/tick! (:src r))
    ((:fanout! r) {:agent-id "he-x:2534913" :event-type :progress})
    (advance! r 200000)
    (liveness/tick! (:src r))
    (is (empty? @(:emitted r)))))

(deftest host-agent-keys-falls-back-to-the-id
  (is (some #{"he-x"} (liveness/host-agent-keys "he-x")))
  (is (= "he-x:42" (first (liveness/host-agent-keys "he-x:42")))))

(deftest a-late-signal-never-reports-twice
  (let [r (rig)]
    (spawn! r "l1" 2000)
    (advance! r 100000)
    (liveness/tick! (:src r))
    ((:fanout! r) {:agent-id "l1" :event-type :started})
    (advance! r 100000)
    (liveness/tick! (:src r))
    (is (= 1 (count @(:emitted r))))
    (is (= 1 (count (senses r))))))

(deftest a-life-signal-during-the-deadline-tick-suppresses-the-sense
  (let [r (rig)
        src (:src r)]
    (spawn! r "l1" 2000)
    (advance! r 100000)
    (let [race-src (assoc src :evidence
                          (reify probe/IProcessEvidence
                            (claimed [_ _ _]
                              (events/emit! [:loop/turn-started {:agent-id "l1" :turn 1}])
                              #{})))]
      (is (empty? (liveness/tick! race-src)))
      (is (empty? @(:emitted r)))
      (is (empty? (liveness/tick! src)))
      (collect/detach! src))))

(deftest lings-present-at-start-and-lings-killed-early-are-not-reported
  (let [r (rig {:start 10000 :initial [{:agent "old" :spawned-at 500}]})]
    (spawn! r "doomed" 11000)
    (liveness/tick! (:src r))
    (swap! (:spawns* r) #(vec (remove (comp #{"doomed"} :agent) %)))
    (advance! r 200000)
    (liveness/tick! (:src r))
    (is (empty? @(:emitted r)))))

(deftest an-unreadable-registry-changes-nothing
  (let [r (rig)]
    (spawn! r "l1" 2000)
    (liveness/tick! (:src r))
    (reset! (:spawns* r) nil)
    (advance! r 200000)
    (is (= [] (liveness/tick! (:src r))))
    (reset! (:spawns* r) [{:agent "l1" :parent "coord-1" :cwd "/work/repo" :spawned-at 2000}])
    (is (= ["l1"] (map :agent-id (liveness/tick! (:src r)))) "the watch survived the gap")))

(deftest a-spawn-without-a-time-counts-from-first-sight
  (let [r (rig)]
    (swap! (:spawns* r) conj {:agent "l1" :parent "coord-1"})
    (advance! r 5000)
    (liveness/tick! (:src r))
    (advance! r 89999)
    (is (empty? (liveness/tick! (:src r))))
    (advance! r 1)
    (is (= 1 (count (liveness/tick! (:src r)))))))

(deftest detach-unregisters-the-life-channel
  (let [r (rig)]
    (is (contains? @(:channels r) liveness/life-channel-id))
    (collect/detach! (:src r))
    (is (empty? @(:channels r)))))

(deftest registry-slaves-become-spawns
  (let [src (liveness/registry-spawn-source
             (constantly (constantly [{:slave/id "l1" :slave/parent "coord" :slave/cwd "/w"
                                       :slave/project-id "hive" :slave/created-at (java.util.Date. 42)}])))]
    (is (= [{:agent "l1" :parent "coord" :cwd "/w" :project "hive" :spawned-at 42}]
           (liveness/spawns src))))
  (is (nil? (liveness/spawns (liveness/registry-spawn-source (constantly nil)))) "off-host")
  (is (nil? (liveness/spawns (liveness/registry-spawn-source
                              (constantly (fn [] (throw (ex-info "down" {})))))))))

(deftest never-started-reports-backend-failure-evidence
  (let [spawn (liveness/slave->spawn
                                    {:slave/id "failed" :slave/created-at 1000
                                     :slave/error-message "sandbox cwd unavailable"
                                     :slave/wire-tail "last provider message"
                                     :slave/sandbox-args ["bwrap" "--ro-bind" "/work"]})
        shout (liveness/never-started-shout spawn 2000 1000)]
    (is (str/includes? (:message shout) "Backend reported: sandbox cwd unavailable"))
    (is (str/includes? (:message shout) "Resolved sandbox: [\"bwrap\""))
    (is (not (str/includes? (:message shout) "last provider message")))
    (is (str/includes? (:message (liveness/never-started-shout
                                  (assoc spawn :backend-error nil) 2000 1000))
                       "Last wire message: last provider message"))))

(deftest never-started-is-a-registered-class-and-documented
  (is (= :sense/never-started
         (classes/classify classes/default-registry {:agent-id "x" :event-type "never-started"})))
  (is (str/includes? (:text (mcp-tool/help-answer)) "never-started"))
  (is (str/includes? (get-in mcp-tool/param-specs ["classes" :description]) "never-started")))
