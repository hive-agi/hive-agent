;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.budget.ask-port-test
  "The ask port turns the :hivemind judge's question into a host hivemind
   ask: registered in the host ask table with the ling's parent and project,
   answered the way `swarm ss reply` answers (respond-ask! puts
   {:decision text :by :ask-id} on the entry's chan), withdrawn when the
   judge stops waiting. Every host here is a stub port; no hive-mcp."
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ask-port :as ask-port]
            [hive-agent.loop.budget.hivemind-judge]
            [hive-agent.swarm.hivemind.conversation :as conv]))

(def ctx {:agent-id "ling-7" :parent-id "coordinator:abc" :project-id "hive-agent"})

(defn- stub-port
  "A host port over a fresh table, recording what it announces."
  []
  (let [announced (atom [])]
    {:asks      (atom {})
     :announce! (fn [event] (swap! announced conj event))
     :announced announced}))

(defn- await-entry
  "The first entry the host table holds, within `ms`."
  [asks ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (if-let [e (first @asks)]
        e
        (when (< (System/currentTimeMillis) deadline)
          (Thread/sleep 5)
          (recur))))))

(defn- await-empty
  [asks ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (cond (empty? @asks) true
            (< (System/currentTimeMillis) deadline) (do (Thread/sleep 5) (recur))
            :else false))))

(defn- hivemind-budget [port timeout-ms]
  (budget/initial {:max-turns 10 :judge :hivemind
                   :ask-timeout-ms timeout-ms
                   :ask-fn (ask-port/ask-fn-for port ctx)}))

(def request {:source :exhausted :turns 6 :reason "ran out" :progress "4 of 5 files"})

;; =============================================================================
;; L1
;; =============================================================================

(deftest the-host-entry-carries-the-lings-routing-ids
  (let [ch (async/chan 1)
        e  (ask-port/host-entry ctx {:ask-id "a1" :from "budget-judge" :question "q?"
                                     :data {:kind :budget/turn-request}}
                                ch 42)]
    (is (= {:question "q?" :options ask-port/answer-options :agent-id "ling-7"
            :parent-id "coordinator:abc" :project-id "hive-agent"
            :kind :budget/turn-request :timestamp 42 :response-chan ch}
           e))
    (testing "a ling with no ids asks as the envelope's sender, without nil ids"
      (let [e (ask-port/host-entry {} {:from "budget-judge" :question "q?"} ch 1)]
        (is (= "budget-judge" (:agent-id e)))
        (is (not (contains? e :parent-id)))
        (is (not (contains? e :project-id)))))
    (testing "what is asked, and why, rides along for whoever renders the ask"
      (let [e (ask-port/host-entry ctx {:ask-id "a1" :question "q?"
                                        :data {:request {:turns 5 :minutes 10 :reason "r" :progress "p"
                                                         :plea-id "p1" :vitals {:big "map"}}}}
                                   ch 42)]
        (is (= {:turns 5 :minutes 10 :reason "r" :progress "p" :plea-id "p1"} (:request e)))))))

(deftest a-coordinators-typed-reply-reaches-the-judge-as-text
  (is (= "grant 5, fine" (ask-port/host-answer {:decision "grant 5, fine" :by "coordinator" :ask-id "a"})))
  (is (= {:decision :deny :by "x"} (ask-port/host-answer {:decision :deny :by "x"}))
      "a programmatic decision passes through whole")
  (is (= "deny" (ask-port/host-answer "deny"))))

(deftest ask-context-keeps-only-the-ids-present
  (is (= {:agent-id "a" :project-id "p"}
         (ask-port/ask-context {:agent-id "a" :parent-id nil :project-id "p" :model "m"}))))

;; =============================================================================
;; L2: through the judge
;; =============================================================================

(deftest the-judges-question-reaches-the-host-with-parent-and-project
  (conv/clear-pending!)
  (let [port    (stub-port)
        b       (hivemind-budget port 30000)
        verdict (future (budget/safe-adjudicate b request))
        [ask-id entry] (await-entry (:asks port) 10000)]
    (is (some? ask-id) "the ask was registered in the host table")
    (is (= "coordinator:abc" (:parent-id entry)))
    (is (= "hive-agent" (:project-id entry)))
    (is (= "ling-7" (:agent-id entry)))
    (is (re-find #"TURN BUDGET REQUEST" (:question entry)))
    (is (= "6 more turns: ran out" (:headline entry)) "and in one line, for whoever is told the answer")
    (is (= [ask-id] (map :ask-id @(:announced port))) "announced once, under the same id")
    (is (= "coordinator:abc" (:parent-id (first @(:announced port)))))
    (testing "answered the way respond-ask! answers, the reply is honoured"
      (async/>!! (:response-chan entry) {:decision "grant 7, real progress"
                                         :by "coordinator" :ask-id ask-id})
      (let [v (deref verdict 10000 ::hung)]
        (is (= :verdict/granted (:adt/variant v)))
        (is (= 7 (:turns v)))
        (is (= :hivemind (:judge v)) "decided by the swarm, not the policy fallback")))
    (is (await-empty (:asks port) 5000) "the host entry is withdrawn once answered")
    (is (zero? (conv/pending-count)))))

(deftest a-denial-from-the-host-denies
  (conv/clear-pending!)
  (let [port    (stub-port)
        verdict (future (budget/safe-adjudicate (hivemind-budget port 30000) request))
        [ask-id entry] (await-entry (:asks port) 10000)]
    (async/>!! (:response-chan entry) {:decision "deny, looping" :by "coordinator" :ask-id ask-id})
    (let [v (deref verdict 10000 ::hung)]
      (is (= :verdict/denied (:adt/variant v)))
      (is (= :hivemind (:judge v))))))

(deftest an-unanswered-host-ask-falls-back-to-policy-and-is-withdrawn
  (conv/clear-pending!)
  (let [port (stub-port)
        b    (hivemind-budget port 150)
        t0   (System/currentTimeMillis)
        v    (budget/safe-adjudicate b request)]
    (is (= :verdict/denied (:adt/variant v)) "silence is a denial, as before the port")
    (is (not= :hivemind (:judge v)) "the policy chain answered, not the swarm")
    (is (< (- (System/currentTimeMillis) t0) 10000) "no wait beyond the judge's own timeout")
    (is (await-empty (:asks port) 5000) "the host entry expires with the judge's park")
    (is (zero? (conv/pending-count)))))

(deftest an-ask-nobody-waits-on-any-more-leaves-the-host-table
  (conv/clear-pending!)
  (let [port    (stub-port)
        verdict (future (budget/safe-adjudicate (hivemind-budget port 60000) request))
        [ask-id _] (await-entry (:asks port) 10000)]
    (conv/deliver-response! ask-id {:timeout true})
    (is (= :verdict/denied (:adt/variant (deref verdict 10000 ::hung))))
    (is (await-empty (:asks port) 5000) "long before its 60 s are over")))

(deftest a-failing-announce-still-leaves-the-ask-answerable
  (conv/clear-pending!)
  (let [port    (assoc (stub-port) :announce! (fn [_] (throw (ex-info "channel down" {}))))
        verdict (future (budget/safe-adjudicate (hivemind-budget port 30000) request))
        [ask-id entry] (await-entry (:asks port) 10000)]
    (async/>!! (:response-chan entry) {:decision "grant 3" :by "coordinator" :ask-id ask-id})
    (is (= :verdict/granted (:adt/variant (deref verdict 10000 ::hung))))))

;; =============================================================================
;; L3: injection
;; =============================================================================

(deftest injection-only-where-a-judge-could-ask-and-a-host-can-answer
  (let [port (stub-port)
        cfg  {:agent-id "ling-7" :parent-id "coordinator:abc" :project-id "hive-agent"
              :turn-budget {:initial 10 :judge :hivemind}}]
    (testing "a host port gives the lease an ask-fn that asks as the config's ling"
      (conv/clear-pending!)
      (let [f (get-in (ask-port/with-ask-fn cfg (ask-port/ask-context cfg) (constantly port))
                      [:turn-budget :ask-fn])
            b (budget/initial {:max-turns 10 :judge :hivemind :ask-timeout-ms 30000 :ask-fn f})
            verdict (future (budget/safe-adjudicate b request))
            [ask-id entry] (await-entry (:asks port) 10000)]
        (is (fn? f))
        (is (= ctx (select-keys entry [:agent-id :parent-id :project-id])))
        (async/>!! (:response-chan entry) {:decision "grant 2" :by "coordinator" :ask-id ask-id})
        (is (= :verdict/granted (:adt/variant (deref verdict 10000 ::hung))))))
    (testing "off-host the config is untouched (today's behaviour)"
      (is (= cfg (ask-port/with-ask-fn cfg ctx (constantly nil)))))
    (testing "no lease declared: the default :vitals judge must still reach the hivemind"
      (let [bare (dissoc cfg :turn-budget)
            out  (ask-port/with-ask-fn bare ctx (constantly port))]
        (is (= [:ask-fn] (keys (:turn-budget out))) "a lease spec holding only the ask-fn")
        (is (fn? (get-in out [:turn-budget :ask-fn])))
        (is (= bare (dissoc out :turn-budget)))))
    (testing "a lease spec that is not a map is left alone"
      (let [odd (assoc cfg :turn-budget 10)]
        (is (= odd (ask-port/with-ask-fn odd ctx (constantly port))))))
    (testing "an explicit ask-fn wins"
      (let [mine (fn [_] :mine)
            c    (assoc-in cfg [:turn-budget :ask-fn] mine)]
        (is (identical? mine (get-in (ask-port/with-ask-fn c ctx (constantly port))
                                     [:turn-budget :ask-fn])))))))
