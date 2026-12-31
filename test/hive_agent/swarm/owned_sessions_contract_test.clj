(ns hive-agent.swarm.owned-sessions-contract-test
  "Contract: after ANY terminal event of a ling, the owned-session ledger
   holds no :live session owned by it, and what the reap stopped was proven
   to be the ling's. The session is recorded the way a ling records it (a
   delegated `code cider spawn` through the tool bridge, on a fake executor),
   the run ends each way a bb run can end, and the reap runs on fake host
   ports installed the way the addon installs real ones. No Emacs, no JVM."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.swarm.owned-sessions :as owned]
            [hive-agent.swarm.owned-sessions-effect :as effect]))

(use-fixtures :each
  (fn [f] (owned/reset-all!) (run-guard/reset-all!) (effect/set-ports! effect/inert-ports)
    (try (f) (finally (effect/await-reaps! 5000) (effect/set-ports! effect/inert-ports)
                      (owned/reset-all!) (run-guard/reset-all!)))))

(defn- fake-ports
  "A fake host where every recorded session's JVM runs (carrying its marker,
   on its port) and Emacs lists it under its spawner, until kill-session."
  [calls]
  (let [killed (atom #{})
        alive  (fn [] (remove #(@killed (:session %)) (vals (owned/ledger))))]
    {:list-sessions (fn [] {:ok (mapv (fn [r] {:name (:session r) :agent-id (:spawner r) :port (:port r)})
                                      (alive))})
     :kill-session! (fn [nm] (swap! calls conj nm) (swap! killed conj nm) {:ok true})
     :process-table (fn [] (mapv (fn [r] {:pid 4242 :exe "/usr/bin/java"
                                          :started-at (java.time.Instant/ofEpochMilli 1)
                                          :argv [(str "-Dhive.owned-session=" (:id r))
                                                 "-m" "nrepl.cmdline" "--port" (str (:port r))]})
                                 (alive)))
     :signal!       (fn [& _] (throw (ex-info "no signal in the default suite" {})))
     :sleep!        (fn [_])
     :live-agent?   (constantly false)
     :rss-kb        (constantly nil)
     :now-ms        #(System/currentTimeMillis)}))

(defn- spawn-through-bridge!
  "Record session NM as AGENT-ID's the way a ling does: a delegated `code
   cider spawn` call through the bridge, answered by a fake executor.
   NAME-KEY is how the ling names it (:name or :session_name)."
  ([agent-id nm seen] (spawn-through-bridge! agent-id nm seen :name))
  ([agent-id nm seen name-key]
   (bridge/execute-tool-call
    (assoc (bridge/make-context {:agent-id agent-id :cwd "/tmp"})
           :resolve-executor (constantly (fn [tool args] (reset! seen [tool args])
                                           {:success true
                                            :result {:text (json/write-str {:name nm :port 7955 :status "starting"})}}))
           :grant-refusal nil
           :guard-decide (fn [& _] nil))
    {:id "c1" :function {:name "code"
                         :arguments (json/write-str {:command "cider spawn" name-key nm})}})))

(defn- named [nm] (first (owned/rows-named nm)))

(deftest the-bridge-records-a-ling-spawn-and-marks-its-process
  (let [seen (atom nil)]
    (spawn-through-bridge! "ling-a" "s1" seen)
    (let [row (named "s1")
          [_ sent] @seen]
      (is (= ["ling-a" "ling-a" 7955 true] ((juxt :owner :spawner :port :marked?) row)))
      (is (= "ling-a" (:agent_id sent)) "Emacs' registry is told the owner")
      (is (some #{(str "-J-Dhive.owned-session=" (:id row))} (:extra_args sent))
          "the JVM's argv carries the row's identity"))))

(deftest m2-a-spawn-named-by-session-name-is-recorded-through-the-bridge
  (spawn-through-bridge! "ling-a" "s2" (atom nil) :session_name)
  (is (= "ling-a" (:owner (named "s2")))))

(deftest a-coordinator-spawn-is-never-recorded-nor-marked
  (let [seen (atom nil)]
    (spawn-through-bridge! "coordinator" "c1" seen)
    (is (nil? (named "c1")))
    (is (nil? (:extra_args (second @seen))))))

(def ^:private endings
  "Each way a bb run ends: [label llm-fn cfg after-start!]."
  [[:completed (fn [_ _] {:content "done"}) {} nil]
   [:truncated (fn [_ _] {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]})
    {:max-turns 1 :turn-budget {:initial 1 :hard-cap 1 :max-extensions 0 :wrap-up? false}} nil]
   [:error (fn [_ _] (throw (ex-info "provider exploded" {}))) {} nil]
   [:context-death (fn [_ _] {:error {:error :llm/call-failed :status 400 :message "HTTP 400"
                                      :body "prompt is too long: 250000 tokens > 200000 maximum"}}) {} nil]
   [:aborted (fn [_ _] (Thread/sleep 3000) {:content "late"}) {} agentic/abort!]
   [:timeout (fn [_ _] (Thread/sleep 3000) {:content "late"}) {}
    #(xs/abort-with! % {:termination :timeout :error "Loop timed out after 0 turns"})]])

(deftest after-any-terminal-event-the-ling-owns-no-live-session
  (doseq [[label llm-fn cfg after-start!] endings]
    (testing (name label)
      (owned/reset-all!)
      (let [agent-id (str "ling-" (name label))
            killed   (atom [])]
        (effect/set-ports! (fake-ports killed))
        (spawn-through-bridge! agent-id "sess" (atom nil))
        (is (= 1 (count (owned/live-owned-by agent-id))) "precondition: it owns one")
        (let [loop (bba/make-bb-agentic-loop
                    (merge {:agent-id agent-id :task "t" :llm-fn llm-fn
                            :chat-points? false :stall-ms 0
                            :shout-fn (fn [& _]) :reap-fn (fn [_])}
                           cfg))]
          (agentic/start! loop {})
          (when after-start! (Thread/sleep 50) (after-start! loop))
          ;; generous: the truncated ending's tool call may cold-load the
          ;; host executor namespaces on a fresh JVM
          (agentic/collect-response! loop {:timeout-ms 60000}))
        (is (empty? (owned/live-owned-by agent-id)) "claimed at the exit, before any reap")
        (is (effect/await-reaps! 5000))
        (is (empty? (owned/rows-named "sess")))
        (is (= ["sess"] @killed))))))
