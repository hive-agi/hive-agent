;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.reply-expired-test
  "`ss reply` to a turn-budget ask that has already expired must say so. It
   is never silently re-routed as a nudge to an 'agent' named by the ask id.
   A grant for a ling whose run is still live is applied to that run; for an
   ended one the answer names the expiry and the way back. Every port is
   injected; nothing is redefined."
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ask-port :as ask-port]
            [hive-agent.loop.budget.hivemind-judge]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.swarm.hivemind.conversation :as conv]
            [hive-contracts.agent.ports]
            [hive-agent.loop.bb-agentic :as bb-agentic]))

(def expired-ask
  {:ask-id "ask-x" :agent-id "lz-steps" :parent-id "coordinator:51986"
   :kind :budget/turn-request :asked-at 1000 :expired-at 121000})

(defn- port
  "A reply port: no pending asks, `expired` {ask-id info}, `runs`
   {agent run-state}, recording every call. `grant!` answers as a live loop."
  [calls expired runs]
  {:pending-ask? #{}
   :expired-ask  (fn [id] (get expired id))
   :run-state    (fn [id] (get runs id))
   :respond!     (fn [id m] (swap! calls conj [:respond id m]) {:ok true :routed :respond})
   :nudge!       (fn [id m] (swap! calls conj [:nudge id m]) {:ok true :routed :nudge})
   :grant!       (fn [agent n] (swap! calls conj [:grant agent n])
                   {:ok true :max-turns (+ 111 n)})})

(def live  {:agent "lz-steps" :spawn-mode :hive-agent :live? true :registry-status :working})
(def ended (assoc live :live? false :registry-status :idle :run-id "e78a4b55"))

(deftest a-reply-to-an-expired-ask-is-never-a-nudge
  (let [calls (atom [])
        r     (api/reply! (port calls {"ask-x" expired-ask} {"lz-steps" ended})
                          {:to "ask-x" :message "deny, looping"})]
    (is (not= :nudge (:routed r)) "the bug: the ask id was nudged as if it were an agent")
    (is (false? (:ok r)))
    (is (= :expired (:routed r)))
    (is (= :reply/ask-expired (:error/type r)))
    (is (= "lz-steps" (:agent r)))
    (is (re-find #"expired" (:error r)))
    (is (= [] @calls) "nothing is nudged, responded to, or granted")))

(deftest a-grant-to-an-expired-ask-of-a-live-ling-is-applied-to-its-run
  (let [calls (atom [])
        r     (api/reply! (port calls {"ask-x" expired-ask} {"lz-steps" live})
                          {:to "ask-x" :message "grant 25, clearly progressing"})]
    (is (true? (:ok r)))
    (is (= :late-grant (:routed r)))
    (is (true? (:expired r)) "the answer still says the ask had expired")
    (is (= 25 (:granted r)))
    (is (= 136 (:max-turns r)))
    (is (re-find #"expired" (:note r)))
    (is (= [[:grant "lz-steps" 25]] @calls))))

(deftest a-grant-to-an-expired-ask-of-an-ended-ling-names-the-expiry-and-the-way-back
  (let [calls (atom [])
        r     (api/reply! (port calls {"ask-x" expired-ask} {"lz-steps" ended})
                          {:to "ask-x" :message "grant 25"})]
    (is (false? (:ok r)))
    (is (= :reply/ask-expired (:error/type r)))
    (is (= :ended (:run-state r)))
    (is (re-find #"expired" (:error r)))
    (is (re-find #"resume=\{run_id: e78a4b55\}" (:error r)))
    (is (= [] @calls) "an ended run is never restarted by a late grant")))

(deftest a-grant-the-live-loop-refuses-is-reported-not-swallowed
  (let [calls (atom [])
        p     (assoc (port calls {"ask-x" expired-ask} {"lz-steps" live})
                     :grant! (fn [_ _] {:ok false :error "hard cap reached"}))
        r     (api/reply! p {:to "ask-x" :message "grant 25"})]
    (is (false? (:ok r)))
    (is (= :reply/ask-expired (:error/type r)))
    (is (re-find #"hard cap reached" (:error r)))))

(deftest a-non-grant-to-an-expired-ask-of-a-live-ling-says-how-to-reach-it
  (let [r (api/reply! (port (atom []) {"ask-x" expired-ask} {"lz-steps" live})
                      {:to "ask-x" :message "what are you doing?"})]
    (is (false? (:ok r)))
    (is (= :reply/ask-expired (:error/type r)))
    (is (re-find #"lz-steps" (:error r)) "names the agent id a nudge should go to")
    (is (re-find #"grant <n>" (:error r)))))

(deftest a-pending-ask-still-wins
  (let [calls (atom [])
        p     (assoc (port calls {"ask-x" expired-ask} {}) :pending-ask? #{"ask-x"})]
    (is (= :respond (:routed (api/reply! p {:to "ask-x" :message "grant 3"}))))
    (is (= [[:respond "ask-x" "grant 3"]] @calls))))

(deftest reply-route-knows-expired-asks
  (is (= :expired (api/reply-route #{} {"ask-x" expired-ask} (constantly nil) "ask-x")))
  (is (= :respond (api/reply-route #{"ask-x"} {"ask-x" expired-ask} (constantly nil) "ask-x")))
  (is (= :nudge   (api/reply-route #{} {} (constantly nil) "lz-steps"))))

(deftest grant-to-loop-raises-a-real-loops-lease
  (let [budget* (atom (budget/initial {:max-turns 10}))
        lp      (reify hive-contracts.agent.ports/IAgenticLoop
                  (cost [_] {:budget (budget/summary @budget*)})
                  (constrain! [_ c] (bb-agentic/apply-constraints! budget* c)))]
    (is (= {:ok true :max-turns 35 :turns 25} (api/grant-to-loop! lp 25)))
    (is (= 35 (budget/limit @budget*)))
    (is (= :external (-> @budget* :extensions last :source)) "recorded as a coordinator grant"))
  (is (false? (:ok (api/grant-to-loop! :not-a-loop 5)))))

;; =============================================================================
;; The ask port remembers what expired, and the sense carries the TTL
;; =============================================================================

(deftest an-unanswered-budget-ask-is-remembered-as-expired
  (conv/clear-pending!)
  (let [expired (atom {})
        p       {:asks (atom {}) :expired expired}
        b       (budget/initial {:max-turns 10 :judge :hivemind :ask-timeout-ms 100
                                 :ask-fn (ask-port/ask-fn-for
                                          p {:agent-id "lz-steps" :parent-id "coordinator:1"})})
        _       (budget/safe-adjudicate b {:source :exhausted :turns 5 :reason "ran out"})
        deadline (+ (System/currentTimeMillis) 5000)]
    (loop [] (when (and (empty? @expired) (< (System/currentTimeMillis) deadline))
               (Thread/sleep 5) (recur)))
    (let [[id info] (first @expired)]
      (is (string? id))
      (is (= "lz-steps" (:agent-id info)))
      (is (= "coordinator:1" (:parent-id info)))
      (is (number? (:expired-at info)))
      (is (= info (ask-port/expired-ask p id))))))

(deftest an-answered-ask-is-not-remembered-as-expired
  (conv/clear-pending!)
  (let [expired (atom {})
        asks    (atom {})
        p       {:asks asks :expired expired}
        b       (budget/initial {:max-turns 10 :judge :hivemind :ask-timeout-ms 30000
                                 :ask-fn (ask-port/ask-fn-for p {:agent-id "lz-steps"})})
        v       (future (budget/safe-adjudicate b {:source :agent :turns 5 :reason "r"}))
        deadline (+ (System/currentTimeMillis) 5000)]
    (loop [] (when (and (empty? @asks) (< (System/currentTimeMillis) deadline))
               (Thread/sleep 5) (recur)))
    (let [[id entry] (first @asks)]
      (async/>!! (:response-chan entry) {:decision "grant 2" :ask-id id}))
    (is (= :verdict/granted (:adt/variant (deref v 10000 ::hung))))
    (is (empty? @expired))))

(deftest the-expired-memory-is-bounded
  (let [m (reduce (fn [m i] (ask-port/remember-expired m (str "a" i) {:expired-at i}))
                  {} (range (+ 10 ask-port/max-expired)))]
    (is (<= (count m) ask-port/max-expired))
    (is (contains? m (str "a" (+ 9 ask-port/max-expired))) "the newest is kept")
    (is (not (contains? m "a0")) "the oldest is dropped")))

(deftest the-host-entry-and-the-sense-carry-the-asks-expiry
  (let [e (ask-port/host-entry {:agent-id "a"} {:question "q?" :timeout-ms 120000}
                               (async/chan 1) 1000)]
    (is (= 121000 (:expires-at e))))
  (let [s (collect/ask->shout "ask-x" {:agent-id "a" :question "q?" :expires-at 121000} 61000)]
    (is (= 121000 (:expires-at s)))
    (is (re-find #"expires in 60s" (:message s))))
  (is (not (re-find #"expires" (:message (collect/ask->shout "x" {:question "q?"} 1))))))
