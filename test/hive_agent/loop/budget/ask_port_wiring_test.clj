;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.budget.ask-port-wiring-test
  "Where the ask port is plugged in, and what it plugs into.

   L3 wiring: both loop factories that build a turn budget
   (bb-agentic/make-bb-loop-factory, agentic/make-transparent-loop-factory)
   hand the budget an :ask-fn bound to the spawning ling's ids, and hand it
   nothing when no host resolves.

   Host integration: over the RELEASED hive-mcp on the :test classpath, the
   port resolves to the host's own ask table, and `swarm ss reply`'s path
   (sixth-sense api/reply! -> messaging/respond-ask!) answers the judge."
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.lifecycle.resources :as resources]
            [hive-agent.loop.agentic :as agentic]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ask-port :as ask-port]
            [hive-agent.loop.budget.hivemind-judge]
            [hive-agent.swarm.hivemind.conversation :as conv]))

(defn- stub-port [] {:asks (atom {}) :announce! (fn [_] nil)})

(def spawn-cfg
  {:task        "t"
   :parent-id   "coordinator:abc"
   :project-id  "hive-agent"
   :chat-points? false
   :turn-budget {:initial 3 :judge :hivemind :ask-timeout-ms 30000}})

(def request {:source :exhausted :turns 4 :reason "ran out" :progress "most of it"})

(defn- await-entry [asks ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (if-let [e (first @asks)]
        e
        (when (< (System/currentTimeMillis) deadline)
          (Thread/sleep 5)
          (recur))))))

(defn- asks-as-ling
  "Run the judge over `b`, return [host-entry verdict] after answering it
   with `reply` through the stub `port`'s chan."
  [port b reply]
  (let [verdict        (future (budget/safe-adjudicate b request))
        [ask-id entry] (await-entry (:asks port) 10000)]
    (async/>!! (:response-chan entry) {:decision reply :by "coordinator" :ask-id ask-id})
    [entry (deref verdict 10000 ::hung)]))

;; =============================================================================
;; L3: the bb loop factory
;; =============================================================================

(deftest the-bb-loop-factory-gives-the-budget-an-ask-fn-bound-to-the-ling
  (conv/clear-pending!)
  (let [port (stub-port)
        built (with-redefs [ask-port/host-ask-port   (constantly port)
                            bba/make-bb-agentic-loop identity]
                ((bba/make-bb-loop-factory {:provider (bbp/->echo [{:content "x"}])})
                 "ling-bb" spawn-cfg))
        b     @(:budget built)]
    (is (fn? (:ask-fn b)) "the budget the kernel reads carries the port's ask-fn")
    (let [[entry v] (asks-as-ling port b "grant 2")]
      (is (= {:agent-id "ling-bb" :parent-id "coordinator:abc" :project-id "hive-agent"}
             (select-keys entry [:agent-id :parent-id :project-id])))
      (is (= :verdict/granted (:adt/variant v)))
      (is (= :hivemind (:judge v))))))

(deftest off-host-the-bb-loop-factory-builds-todays-budget
  (let [built (with-redefs [ask-port/host-ask-port   (constantly nil)
                            bba/make-bb-agentic-loop identity]
                ((bba/make-bb-loop-factory {:provider (bbp/->echo [{:content "x"}])})
                 "ling-bb" spawn-cfg))]
    (is (nil? (:ask-fn @(:budget built))) "no ask-fn: the judge falls through to policy")))

;; =============================================================================
;; L3: the transparent loop factory
;; =============================================================================

(deftest the-transparent-loop-factory-gives-the-lease-an-ask-fn-bound-to-the-ling
  (conv/clear-pending!)
  (let [port  (stub-port)
        seen  (atom nil)
        _     (with-redefs [ask-port/host-ask-port         (constantly port)
                            agentic/make-transparent-loop  (fn [cfg] (reset! seen cfg) {})
                            resources/register-channel!    (fn [& _] nil)]
                ((agentic/make-transparent-loop-factory) "ling-tl" spawn-cfg))
        f     (get-in @seen [:turn-budget :ask-fn])]
    (is (fn? f))
    (let [[entry v] (asks-as-ling port
                                  (budget/initial {:max-turns 3 :judge :hivemind
                                                   :ask-timeout-ms 30000 :ask-fn f})
                                  "deny")]
      (is (= {:agent-id "ling-tl" :parent-id "coordinator:abc" :project-id "hive-agent"}
             (select-keys entry [:agent-id :parent-id :project-id])))
      (is (= :verdict/denied (:adt/variant v)))
      (is (= :hivemind (:judge v))))))

;; =============================================================================
;; Host integration: the released hive-mcp on the :test classpath
;; =============================================================================

(deftest a-budget-ask-is-a-host-ask-that-ss-reply-answers
  (conv/clear-pending!)
  (let [port (ask-port/host-ask-port)]
    (is (some? port) "hive-mcp is on the :test classpath, so the host resolves")
    (when port
        (let [host-asks @(requiring-resolve 'hive-mcp.hivemind.state/pending-asks)
            reply!    (requiring-resolve 'hive-agent.sixth-sense.api/reply!)
            ctx       {:agent-id "ling-host" :parent-id "coordinator:abc" :project-id "hive-agent"}
            b         (budget/initial {:max-turns 3 :judge :hivemind :ask-timeout-ms 30000
                                       :ask-fn (ask-port/ask-fn-for port ctx)})]
        (is (identical? host-asks (:asks port)) "the table sixth-sense watches")
        (let [verdict        (future (budget/safe-adjudicate b request))
              [ask-id entry] (await-entry host-asks 10000)]
          (is (= "coordinator:abc" (:parent-id entry)))
          (is (= "hive-agent" (:project-id entry)))
          (testing "`swarm ss reply <ask-id> <text>` answers the judge"
            (is (:ok (reply! {:to ask-id :message "grant 5, keep going"})))
            (let [v (deref verdict 10000 ::hung)]
              (is (= :verdict/granted (:adt/variant v)))
              (is (= 5 (:turns v)))
              (is (= :hivemind (:judge v)))))
          (is (not (contains? @host-asks ask-id)) "withdrawn once answered"))))))
