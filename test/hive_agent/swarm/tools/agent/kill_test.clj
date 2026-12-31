;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.tools.agent.kill-test
  "agent kill / kill-batch against a stub KillHost: ownership, cascade order,
   the cancelled tree, cross-root de-duplication, and the abort-before-
   unregister order against a real run-guard loop."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.tools.agent.kill :as kill]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.liveness :as liveness]
            [hive-contracts.agent.ports :as agentic]
            [clojure.string :as str]
            [taoensso.timbre :as log]))

(defn- stub-host
  "A KillHost over ROWS (id -> row). Records kill order in the returned atom.
   FAIL is a set of ids whose kill fails."
  ([rows] (stub-host rows #{}))
  ([rows fail]
   (let [killed (atom [])]
     [{:get-slave        #(get rows %)
       :all-slaves       #(vals rows)
       :project-of-dir   (fn [dir] (when dir (str "proj-" dir)))
       :kill-ling!       (fn [id _row]
                           (swap! killed conj id)
                           {:killed? (not (contains? fail id)) :id id})
       :kill-via-editor! (constantly nil)
       :run-for-agent    (constantly nil)
       :reap-run!        (constantly nil)}
      killed])))

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(def tree
  {"root" {:slave/id "root" :slave/project-id "proj-x"}
   "c1"   {:slave/id "c1" :slave/parent "root" :slave/project-id "proj-x"}
   "c2"   {:slave/id "c2" :slave/parent "root" :slave/project-id "proj-x"}
   "g1"   {:slave/id "g1" :slave/parent "c1" :slave/project-id "proj-x"}
   "other" {:slave/id "other" :slave/project-id "proj-y"}})

(deftest kill-cascades-leaves-first-by-default
  (let [[host killed] (stub-host tree)
        resp (kill/handle-kill* host {:agent_id "root"})
        b    (body resp)]
    (is (not (:isError resp)))
    (is (= ["g1" "c1" "c2" "root"] @killed))
    (is (= ["g1" "c1" "c2"] (mapv :id (:cancelled b))))
    ;; No live loop held any of these ids: killed, but nothing was aborted.
    (is (every? #(= "killed" (:status %)) (:cancelled b)))
    (is (every? #(false? (:aborted %)) (:cancelled b)))
    (is (every? #(= "root" (:killed-by %)) (:cancelled b)))
    (is (= "c1" (:parent (first (:cancelled b)))))))

(defn- not-found-host
  "A KillHost whose backend kill answers :not-found for ROW, recording editor
   and remove-slave calls."
  [row]
  (let [calls (atom [])]
    [{:get-slave        (fn [id] (when (= "a" id) row))
      :all-slaves       (constantly [row])
      :project-of-dir   (constantly nil)
      :kill-ling!       (fn [id _] {:killed? false :id id :reason :not-found})
      :kill-via-editor! (fn [id] (swap! calls conj [:editor id]) {:killed? true :id id :via :vessel})
      :remove-slave!    (fn [id] (swap! calls conj [:remove id]))
      :run-for-agent    (constantly nil)
      :reap-run!        (constantly nil)}
     calls]))

(deftest an-orphan-headless-row-is-removed-by-kill
  ;; an earlier bug report: rows whose loop was gone answered
  ;; "backend has no loop for it ... Row kept" and could never be cleared.
  (testing "no editor fallback; the orphan row is removed and reported orphaned"
    (let [[host calls] (not-found-host {:slave/id "a" :ling/spawn-mode :hive-agent})
          resp (kill/handle-kill* host {:agent_id "a" :cascade false})
          b    (body resp)]
      (is (not (:isError resp)))
      (is (true? (:killed? b)))
      (is (true? (:orphaned? b)))
      (is (false? (:aborted? b)) "nothing was running to abort")
      (is (= "not-found" (:backend-reason b)))
      (is (= [[:remove "a"]] @calls) "remove-slave!, never the editor")))
  (testing "kill-batch clears a set of orphan rows"
    (let [calls (atom [])
          rows  (into {} (for [i (range 3)] [(str "s" i) {:slave/id (str "s" i)
                                                          :ling/spawn-mode :hive-agent}]))
          host  {:get-slave        #(get rows %)
                 :all-slaves       #(vals rows)
                 :project-of-dir   (constantly nil)
                 :kill-ling!       (fn [id _] {:killed? false :id id :reason :not-found})
                 :kill-via-editor! (fn [id] (swap! calls conj [:editor id]) nil)
                 :remove-slave!    (fn [id] (swap! calls conj [:remove id]))
                 :run-for-agent    (constantly nil)
                 :reap-run!        (constantly nil)}
          b     (body (kill/handle-kill-batch* host {:agent_ids ["s0" "s1" "s2"]}))]
      (is (= ["s0" "s1" "s2"] (:killed b)))
      (is (= [] (:failed b)))
      (is (= [[:remove "s0"] [:remove "s1"] [:remove "s2"]] @calls))))
  (testing "a host without remove-slave! cannot clear it: an error, the row kept"
    (let [[base _] (not-found-host {:slave/id "a" :ling/spawn-mode :hive-agent})
          resp (kill/handle-kill* (dissoc base :remove-slave!) {:agent_id "a" :cascade false})]
      (is (:isError resp))
      (is (str/includes? (:text resp) "not-found")))))

(deftest a-kill-that-removes-a-row-forgets-the-stored-one
  (let [calls   (atom [])
        kill!   (fn [store-fails? overrides]
                  (reset! calls [])
                  (with-redefs-fn
                    {#'kill/call-host
                     (fn [sym & args]
                       (case (name sym)
                         "remove-slave!"       (swap! calls conj [:remove (first args)])
                         "get-swarm-bootstrap" ::store
                         "-forget-slave!"      (if store-fails?
                                                 (throw (ex-info "store down" {}))
                                                 (swap! calls conj [:forget args]))
                         "invoke"              {:success true}))}
                    #(let [[host _] (not-found-host {:slave/id "a" :ling/spawn-mode :hive-agent})]
                       (kill/kill-one! (merge host
                                              (select-keys kill/host-kill-host [:remove-slave!])
                                              overrides)
                                       "a"))))
        dropped [[:remove "a"] [:forget [::store "a"]]]]
    (testing "an orphan row"
      (kill! false nil)
      (is (= dropped @calls)))
    (testing "a row whose live loop the kill ended"
      (kill! false {:live-loop   (constantly ::loop)
                    :abort-loop! (constantly {:aborted? true})
                    :await-exit! (constantly true)})
      (is (= dropped @calls)))
    (testing "a name the registry has no row for: the answer says it is free"
      (kill! false {:get-slave (constantly nil) :kill-via-editor! (constantly nil)})
      (is (= dropped @calls)))
    (testing "a ling the editor ended"
      (kill! false (assoc (select-keys kill/host-kill-host [:kill-via-editor!])
                          :get-slave (constantly {:slave/id "a" :ling/spawn-mode :vterm})))
      (is (= dropped @calls)))
    (testing "a store that fails does not undo the kill"
      (is (true? (get-in (kill! true nil) [:result :killed?]))))))

(deftest a-headless-ling-its-backend-lost-is-not-reported-killed
  (testing "a live loop the kill aborted ends it: the row is removed, the kill stands"
    (let [[base calls] (not-found-host {:slave/id "a" :ling/spawn-mode :hive-agent})
          host (assoc base
                      :live-loop   (fn [id] (when (= "a" id) ::loop))
                      :abort-loop! (constantly {:aborted? true})
                      :await-exit! (constantly true))
          r    (kill/kill-one! host "a")]
      (is (= "a" (:killed r)))
      (is (true? (get-in r [:result :killed?])))
      (is (true? (get-in r [:result :aborted?])))
      (is (= [[:remove "a"]] @calls))))
  (testing "a terminal-backed ling still falls back to the editor"
    (doseq [mode [:claude :vterm nil]]
      (let [[host calls] (not-found-host {:slave/id "a" :ling/spawn-mode mode})
            r (kill/kill-one! host "a")]
        (is (= :vessel (get-in r [:result :via])) (pr-str mode))
        (is (= [[:editor "a"]] @calls) (pr-str mode))))))

(defn- modeless-host
  "A KillHost for a row with NO spawn mode. EVIDENCE is the host's headless
   evidence (:run-for-agent answer); BACKEND is what :headless-backend names.
   Records the mode the backend kill saw and every editor call."
  [evidence backend]
  (let [calls (atom [])
        row   {:slave/id "a" :slave/project-id "p"}]
    [{:get-slave        (fn [id] (when (= "a" id) row))
      :all-slaves       (constantly [row])
      :project-of-dir   (constantly nil)
      :kill-ling!       (fn [id r] (swap! calls conj [:backend id (:ling/spawn-mode r)])
                          {:killed? true :id id})
      :kill-via-editor! (fn [id] (swap! calls conj [:editor id])
                          {:killed? false :id id :via :vessel})
      :headless-backend (constantly backend)
      :remove-slave!    (fn [id] (swap! calls conj [:remove id]))
      :run-for-agent    (fn [id] (when (and evidence (= "a" id)) evidence))
      :reap-run!        (constantly nil)}
     calls]))

(deftest a-modeless-headless-row-is-killed-by-the-headless-backend
  (testing "a registered run makes the row headless: the backend kills it, the editor is never asked"
    (let [[host calls] (modeless-host "run-1" :hive-agent)
          r (kill/kill-one! host "a")]
      (is (= "a" (:killed r)))
      (is (true? (get-in r [:result :killed?])))
      (is (= [[:backend "a" :hive-agent]] (filterv #(not= :remove (first %)) @calls)))
      (is (not-any? #(= :editor (first %)) @calls))))
  (testing "a live loop is evidence too, even with no registered run"
    (let [[base calls] (modeless-host nil :hive-agent)
          host (assoc base :live-loop (constantly ::loop)
                           :abort-loop! (constantly {:aborted? true})
                           :await-exit! (constantly true))
          r    (kill/kill-one! host "a")]
      (is (true? (get-in r [:result :killed?])))
      (is (true? (get-in r [:result :aborted?])))
      (is (not-any? #(= :editor (first %)) @calls)))))

(deftest a-modeless-headless-row-with-no-backend-is-refused-not-sent-to-the-editor
  (let [[host calls] (modeless-host "run-1" nil)
        resp (kill/handle-kill* host {:agent_id "a" :cascade false})]
    (is (:isError resp) "a clear refusal, not a silent aborted? false")
    (is (str/includes? (:text resp) "not killed"))
    (is (str/includes? (:text resp) "no-headless-backend"))
    (is (= [] @calls) "neither the backend, the editor nor remove-slave! is called")))

(deftest a-modeless-row-with-no-headless-evidence-stays-legacy-terminal
  (let [[base calls] (modeless-host nil :hive-agent)
        host (assoc base :kill-ling! (fn [id r] (swap! calls conj [:backend id (:ling/spawn-mode r)])
                                       {:killed? false :id id :reason :not-found})
                         :kill-via-editor! (fn [id] (swap! calls conj [:editor id])
                                             {:killed? true :id id :via :vessel}))
        r (kill/kill-one! host "a")]
    (is (= [[:backend "a" nil] [:editor "a"]] @calls)
        "no run, no live loop: the legacy path, the row's own nil mode, then the editor fallback")
    (is (= :vessel (get-in r [:result :via])))))

(deftest a-kill-tells-the-pulse-its-outcome
  (testing "a killed agent's beat is ended"
    (let [notes    (atom [])
          [base _] (stub-host tree)
          host     (assoc base :note-pulse! (fn [id o] (swap! notes conj [id o])))]
      (kill/kill-one! host "other")
      (is (= [["other" :aborted]] @notes))))
  (testing "a loop that has not exited reads aborting, not working"
    (let [notes    (atom [])
          [base _] (stub-host tree)
          host     (assoc base
                          :note-pulse! (fn [id o] (swap! notes conj [id o]))
                          :live-loop   (constantly ::loop)
                          :abort-loop! (constantly {:aborted? true})
                          :await-exit! (constantly false))
          r        (kill/kill-one! host "other")]
      (is (= :aborting (get-in r [:result :state])))
      (is (= [["other" :aborting]] @notes))))
  (testing "a failed kill notes nothing, and a throwing pulse never fails the kill"
    (let [notes    (atom [])
          [base _] (stub-host tree #{"other"})
          host     (assoc base :note-pulse! (fn [id o] (swap! notes conj [id o])))]
      (kill/kill-one! host "other")
      (is (= [] @notes)))
    (let [[base _] (stub-host tree)
          host     (assoc base :note-pulse! (fn [_ _] (throw (ex-info "pulse down" {}))))]
      (is (= "other" (:killed (kill/kill-one! host "other")))))))

(deftest kill-reaps-only-the-owned-run-after-success
  (let [calls (atom [])
        [base _] (stub-host {"agent" {:slave/project-id "project"}})
        host (assoc base
                    :run-for-agent (fn [id] (swap! calls conj [:lookup id]) "owned-run")
                    :reap-run! (fn [run-id]
                                 (swap! calls conj [:reap run-id])
                                 [{:pid 42 :reason :recorded-child}]))
        response (body (kill/handle-kill* host {:agent_id "agent"}))]
    (is (= [[:lookup "agent"] [:reap "owned-run"]] @calls))
    (is (= [{:pid 42 :reason "recorded-child"}] (:reaped response))))
  (let [calls (atom [])
        [base _] (stub-host {"agent" {:slave/project-id "project"}} #{"agent"})
        host (assoc base :run-for-agent (fn [_] (swap! calls conj :lookup) "run")
                         :reap-run! (fn [_] (swap! calls conj :reap)))]
    (kill/handle-kill* host {:agent_id "agent"})
    (is (empty? @calls))))

(deftest a-throwing-reap-keeps-the-kill-and-reports-reap-error
  ;; The kill already happened; a fault in the process-table or signal port
  ;; after it must not turn the answer into an error. The throw is logged.
  (let [logged (atom [])
        [base killed] (stub-host {"agent" {:slave/project-id "project"}})
        host (assoc base
                    :run-for-agent (constantly "owned-run")
                    :reap-run! (fn [_] (throw (ex-info "process table unreadable" {}))))
        resp (log/with-merged-config
               {:appenders {:capture {:enabled? true :min-level :warn
                                      :fn (fn [{:keys [vargs]}]
                                            (swap! logged conj (pr-str vargs)))}}}
               (kill/handle-kill* host {:agent_id "agent"}))
        b    (body resp)]
    (is (not (:isError resp)))
    (is (= ["agent"] @killed))
    (is (true? (:killed? b)))
    (is (= "process table unreadable" (:reap-error b)))
    (is (some (fn [s] (and (str/includes? s "process table unreadable")
                           (str/includes? s "owned-run")))
              @logged)
        "the reap failure is logged with its run id")))

(deftest cascade-false-kills-only-the-root
  (doseq [off [false "false"]]
    (let [[host killed] (stub-host tree)
          b (body (kill/handle-kill* host {:agent_id "root" :cascade off}))]
      (is (= ["root"] @killed))
      (is (= [] (:cancelled b))))))

(deftest denied-root-touches-nothing
  (let [[host killed] (stub-host tree)
        resp (kill/handle-kill* host {:agent_id "root" :directory "y"})]
    (is (:isError resp))
    (is (re-find #"belongs to project" (:text resp)))
    (is (= [] @killed)))
  (testing "force_cross_project overrides"
    (let [[host killed] (stub-host tree)]
      (kill/handle-kill* host {:agent_id "root" :directory "y" :force_cross_project true})
      (is (= 4 (count @killed))))))

(deftest failed-descendant-is-reported
  (let [[host _] (stub-host tree #{"g1"})
        b (body (kill/handle-kill* host {:agent_id "root"}))]
    (is (= {:id "g1" :status "failed"}
           (select-keys (first (:cancelled b)) [:id :status])))))

(deftest unknown-agent-is-an-error
  (let [[host killed] (stub-host tree)
        resp (kill/handle-kill* host {:agent_id "ghost"})]
    (is (:isError resp))
    (is (re-find #"Agent not found: ghost" (:text resp)))
    (is (= [] @killed))))

(deftest blank-agent-id-is-refused
  (let [[host _] (stub-host tree)]
    (is (:isError (kill/handle-kill* host {})))
    (is (:isError (kill/handle-kill-batch* host {:agent_ids []})))))

(deftest batch-dedups-across-roots
  (let [[host killed] (stub-host tree)
        b (body (kill/handle-kill-batch* host {:agent_ids ["c1" "root" "c1"]}))]
    (is (= ["g1" "c1" "c2" "root"] @killed))
    (is (= {:total 4 :roots 2 :killed 4 :failed 0} (:summary b)))
    (is (= {"g1" "c1" "c1" "c1" "c2" "root" "root" "root"}
           (into {} (map (juxt :id :killed-by)) (:cancelled b))))))

(deftest batch-refuses-a-denied-root-whole
  (let [[host killed] (stub-host tree)
        b (body (kill/handle-kill-batch* host {:agent_ids ["root" "other"] :directory "y"}))]
    (is (= ["other"] @killed))
    (is (= ["root"] (mapv :id (:failed b))))))

(defn- running-loop
  "A run loop that claims AGENT-ID in the run-guard and turns on a thread
   until aborted. With :ignore-abort? the thread keeps running after abort!
   (a tool call that ignores interrupts). Returns {:loop :turns :thread}."
  [agent-id & {:keys [ignore-abort?]}]
  (let [stop?   (atom false)
        ended?  (atom false)
        live?   (atom true)
        turns   (atom 0)
        thread  (Thread. ^Runnable
                         (fn []
                           (try
                             (loop []
                               (when-not @stop?
                                 (swap! turns inc)
                                 (Thread/sleep 5)
                                 (recur)))
                             (catch InterruptedException _ nil)
                             (finally (reset! live? false)))))
        lp      (reify agentic/IAgenticLoop
                  (abort! [_]
                    (reset! ended? true)
                    (when-not ignore-abort? (reset! stop? true))
                    {:aborted? true})
                  (cost [_] {:thread-live? @live?}))]
    (.setDaemon thread true)
    (is (run-guard/claim! agent-id lp #(not @ended?)))
    (.start thread)
    {:loop lp :turns turns :thread thread :stop! #(reset! stop? true)}))

(defn- guarded-host
  "stub-host over ROWS wired to the real run-guard, with a short exit grace.
   kill-ling! records, per id, whether a live loop still held it at the
   moment it was unregistered."
  [rows]
  (let [[base killed] (stub-host rows)
        live-at-kill (atom {})
        host (assoc base
                    :kill-ling! (fn [id row]
                                  (swap! live-at-kill assoc id (some? (run-guard/live id)))
                                  ((:kill-ling! base) id row))
                    :live-loop   run-guard/live
                    :abort-loop! agentic/abort!
                    :await-exit! #(liveness/await-exit! % 1000))]
    [host killed live-at-kill]))

(deftest kill-batch-stops-the-run-loop-before-unregistering
  (run-guard/reset-all!)
  (try
    (let [rows {"a" {:slave/id "a" :slave/project-id "p"}
                "b" {:slave/id "b" :slave/project-id "p"}}
          la   (running-loop "a")
          lb   (running-loop "b")
          [host killed live-at-kill] (guarded-host rows)
          _    (Thread/sleep 30)
          b    (body (kill/handle-kill-batch* host {:agent_ids ["a" "b"]}))]
      (is (= ["a" "b"] @killed))
      (is (= {"a" false "b" false} @live-at-kill)
          "the loop was aborted before its agent was unregistered")
      (doseq [{:keys [thread turns]} [la lb]]
        (is (not (.isAlive ^Thread thread)) "the run loop thread exited")
        (let [n @turns]
          (Thread/sleep 30)
          (is (= n @turns) "no turn runs after kill-batch")))
      (is (nil? (run-guard/live "a")))
      (is (= ["a" "b"] (:aborted b)))
      (is (= [] (:aborting b)))
      (is (every? #(and (true? (:aborted %)) (= "aborted" (:status %))) (:cancelled b))))
    (finally (run-guard/reset-all!))))

(deftest aborted-is-false-when-nothing-was-aborted
  (run-guard/reset-all!)
  (let [[host killed] (guarded-host {"idle" {:slave/id "idle" :slave/project-id "p"}})
        b (body (kill/handle-kill-batch* host {:agent_ids ["idle"]}))]
    (is (= ["idle"] @killed) "a registered ling with no live loop is still killed")
    (is (= [] (:aborted b)))
    (is (= {:id "idle" :status "killed" :aborted false}
           (select-keys (first (:cancelled b)) [:id :status :aborted]))))
  (testing "handle-kill: the root's answer says :aborted? false"
    (let [[host _] (guarded-host {"idle" {:slave/id "idle" :slave/project-id "p"}})
          b (body (kill/handle-kill* host {:agent_id "idle"}))]
      (is (true? (:killed? b)))
      (is (false? (:aborted? b))))))

(deftest kill-reaches-a-live-loop-with-no-registry-row
  ;; "Agent not found" must not hide a loop that still runs under the id.
  (run-guard/reset-all!)
  (try
    (let [{:keys [thread]} (running-loop "ghost")
          [host killed] (guarded-host {})
          resp (kill/handle-kill* host {:agent_id "ghost"})
          b    (body resp)]
      (is (not (:isError resp)))
      (is (= [] @killed))
      (is (true? (:aborted? b)))
      (is (not (.isAlive ^Thread thread))))
    (finally (run-guard/reset-all!))))

(deftest a-loop-that-outlives-the-grace-stays-registered
  (run-guard/reset-all!)
  (let [{:keys [stop!]} (running-loop "slow" :ignore-abort? true)
        [base killed] (guarded-host {"slow" {:slave/id "slow" :slave/project-id "p"}})
        host (assoc base :await-exit! #(liveness/await-exit! % 100))]
    (try
      (let [b (body (kill/handle-kill-batch* host {:agent_ids ["slow"]}))]
        (is (= [] @killed) "not unregistered while its loop still runs")
        (is (= ["slow"] (:aborting b)))
        (is (= [] (:killed b)) "an aborting id is not reported as killed")
        (is (= 0 (:killed (:summary b))))
        (is (= "aborting" (:status (first (:cancelled b))))))
      (finally (stop!) (run-guard/reset-all!)))))

(deftest a-row-with-no-live-process-is-removed-by-kill
  ;; HIVE-FB-3 item 4: kill answered "agent not found" while the registry row
  ;; stayed and blocked reusing the name. A row nothing backs is removed and
  ;; the answer says so.
  (testing "a terminal-backed row whose editor kill finds nothing is removed"
    (let [calls (atom [])
          row   {:slave/id "a" :ling/spawn-mode :vterm}
          host  {:get-slave        (fn [id] (when (= "a" id) row))
                 :all-slaves       (constantly [row])
                 :project-of-dir   (constantly nil)
                 :kill-ling!       (fn [id _] {:killed? false :id id :reason :not-found})
                 :kill-via-editor! (constantly nil)
                 :remove-slave!    (fn [id] (swap! calls conj [:remove id]))
                 :run-for-agent    (constantly nil)
                 :reap-run!        (constantly nil)}
          r     (kill/kill-one! host "a")]
      (is (= "a" (:killed r)))
      (is (true? (get-in r [:result :killed?])))
      (is (true? (get-in r [:result :orphaned?])))
      (is (true? (get-in r [:result :row-removed?])))
      (is (= :not-found (get-in r [:result :backend-reason])))
      (is (= [[:remove "a"]] @calls) "the dead row is removed")))
  (testing "a backend that answers :not-alive also clears the row"
    (let [calls (atom [])
          row   {:slave/id "a" :ling/spawn-mode :hive-agent}
          host  {:get-slave        (fn [id] (when (= "a" id) row))
                 :all-slaves       (constantly [row])
                 :project-of-dir   (constantly nil)
                 :kill-ling!       (fn [id _] {:killed? false :id id :reason :not-alive})
                 :kill-via-editor! (constantly nil)
                 :remove-slave!    (fn [id] (swap! calls conj [:remove id]))
                 :run-for-agent    (constantly nil)
                 :reap-run!        (constantly nil)}
          r     (kill/kill-one! host "a")]
      (is (true? (get-in r [:result :row-removed?])))
      (is (= [[:remove "a"]] @calls)))))

(deftest kill-with-no-row-clears-any-stale-row-and-says-the-name-is-free
  (let [calls (atom [])
        host  {:get-slave        (constantly nil)
               :all-slaves       (constantly [])
               :project-of-dir   (constantly nil)
               :kill-ling!       (fn [id _] {:killed? false :id id :reason :not-found})
               :kill-via-editor! (constantly nil)
               :remove-slave!    (fn [id] (swap! calls conj [:remove id]))
               :run-for-agent    (constantly nil)
               :reap-run!        (constantly nil)}
        resp  (kill/handle-kill* host {:agent_id "ghost"})
        text  (:text resp)]
    (is (:isError resp))
    (is (re-find #"Agent not found: ghost" text))
    (is (re-find #"name is free to reuse" text))
    (is (= [[:remove "ghost"]] @calls) "any stale row is cleared best-effort")))
