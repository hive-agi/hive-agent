;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.sixth-sense.silence-test
  "api/silence-wakers! (hive-tmux S2): the pure plans, then the boundary over
   stub ports (an atom mute store, an atom await registry, a settable clock).
   No with-redefs, no host."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.instrument :as mi]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.silence :as silence]))

(def me "coordinator:6fe2d4c2")
(def my-pid "coordinator:4242")
(def other "coordinator:deadbeef")

(defn- aw [id status owner flt]
  {:id id :status status :owner (merge {:kind :hive-agent-run} owner)
   :subscription {:type :manual :filter flt :dedup-key nil} :deadline nil :prompt "go on"})

(def awaiters
  [(aw "a-own" :armed {:ling-id me :run-id "run-1"} nil)
   (aw "a-to" :pending {} {:to me})
   (aw "a-resumed" :pending {:ling-id (str me "-w-1234abcd-1")} nil)
   (aw "a-other" :armed {:ling-id other :run-id "run-9"} nil)
   (aw "a-ling" :armed {:ling-id "my-ling" :parent me} {:to "my-ling"})
   (aw "a-woken" :woken {:ling-id me} nil)
   (aw "a-waking" :waking {:ling-id me} nil)])

(defn- stub-ports
  "Ports over atoms: mutes, a registry of `as` keyed by id, a clock."
  [as]
  (let [mutes (atom {}) reg (atom (into (sorted-map) (map (juxt :id identity)) as))
        clock (atom 1000) n (atom 0) armed (atom [])]
    {:mutes    {:read #(deref mutes) :write! #(reset! mutes %)}
     :awaiters {:list    #(vec (vals @reg))
                :cancel! (fn [id] (swap! reg update id assoc :status :cancelled))
                :create! (fn [req] (let [id (str "new-" (swap! n inc))
                                         a (merge req {:id id :status :pending})]
                                     (swap! reg assoc id a) a))
                :arm!    (fn [id run] (swap! armed conj [id run])
                           (swap! reg update id assoc :status :armed))}
     :now-ms   #(deref clock)
     ::mutes mutes ::reg reg ::clock clock ::armed armed}))

(defn- status-of [ports id] (get-in @(::reg ports) [id :status]))

(deftest the-plan-is-scoped-to-the-given-coordinator
  (let [p (silence/silence-plan {:agent-ids [me my-pid "my-ling"] :session-id "s"} {} awaiters 1000)]
    (is (= [me my-pid] (:silenced p)))
    (is (= ["my-ling"] (:refused p)) "a non-coordinator id is never silenced")
    (is (= ["a-own" "a-to" "a-resumed"] (:cancel p))
        "own, addressed and resumed-from awaiters; never another coordinator's, a ling's, or a non-live one")
    (is (= (+ 1000 silence/default-ttl-ms) (:until p)))
    (is (= "s" (get-in p [:mutes me :session-id])))))

(deftest the-ttl-is-clamped
  (is (= silence/max-ttl-ms (silence/clamp-ttl (* 10 silence/max-ttl-ms))))
  (is (= silence/default-ttl-ms (silence/clamp-ttl nil)))
  (is (= silence/default-ttl-ms (silence/clamp-ttl -5))))

(deftest silencing-is-idempotent-and-touches-nobody-else
  (let [ports (stub-ports awaiters)
        r1 (api/silence-wakers! ports {:agent-ids [me my-pid] :session-id "6fe2d4c2-aa"})
        r2 (api/silence-wakers! ports {:agent-ids [me my-pid] :session-id "6fe2d4c2-aa"})]
    (is (= [me my-pid] (:silenced r1)))
    (is (= #{"a-own" "a-to" "a-resumed"} (set (:awaiters-cancelled r1))))
    (is (= [] (:silenced r2)))
    (is (= [me my-pid] (:already r2)))
    (is (= [] (:awaiters-cancelled r2)) "a second call cancels nothing")
    (is (nil? (:until r2)))
    (is (= :armed (status-of ports "a-other")))
    (is (= :armed (status-of ports "a-ling")))
    (is (= :waking (status-of ports "a-waking")))
    (is (api/wakers-silenced? ports [me]))
    (is (not (api/wakers-silenced? ports [other])))
    (testing "the result survives hive-tmux's recording (plain data)"
      (is (m/validate silence/SilenceResult r1)))))

(deftest unsilencing-brings-the-awaiters-back
  (let [ports (stub-ports awaiters)
        _ (api/silence-wakers! ports {:agent-ids [me]})
        r (api/unsilence-wakers! ports [me])]
    (is (= [me] (:restored r)))
    (is (= #{"a-own" "a-to" "a-resumed"} (set (map :was (:awaiters-restored r)))))
    (is (every? :now (:awaiters-restored r)))
    (is (= [["new-1" "run-1"]] @(::armed ports)) "an armed awaiter with a run is re-armed")
    (is (not (api/wakers-silenced? ports [me])))
    (is (= {:restored [] :awaiters-restored []} (api/unsilence-wakers! ports [me]))
        "a second unmute is a no-op")))

(deftest an-expired-silence-is-lifted-by-the-next-call
  (let [ports (stub-ports awaiters)]
    (api/silence-wakers! ports {:agent-ids [me] :ttl-ms 500})
    (is (api/wakers-silenced? ports [me]))
    (reset! (::clock ports) 1600)
    (is (not (api/wakers-silenced? ports [me])) "a mute past :until no longer mutes")
    (testing "the sweep re-creates what an expired silence cancelled"
      (let [r (silence/restore! ports nil)]
        (is (= [me] (:restored r)))
        (is (= 3 (count (:awaiters-restored r))))
        (is (= {} @(::mutes ports)))))))

(deftest a-past-deadline-awaiter-is-reported-not-recreated
  (let [ports (stub-ports [(assoc (aw "a-dl" :pending {:ling-id me} nil) :deadline 1200)])]
    (api/silence-wakers! ports {:agent-ids [me]})
    (reset! (::clock ports) 1300)
    (is (= [{:was "a-dl" :error :deadline-passed}]
           (:awaiters-restored (api/unsilence-wakers! ports [me]))))))

(deftest off-host-silencing-still-mutes
  (let [mutes (atom {})
        ports {:mutes {:read #(deref mutes) :write! #(reset! mutes %)} :awaiters nil :now-ms (constantly 5)}
        r (api/silence-wakers! ports {:agent-ids [me]})]
    (is (= [me] (:silenced r)))
    (is (= [] (:awaiters-cancelled r)))
    (is (contains? @mutes me))))

(deftest the-file-mutes-port-round-trips
  (let [f (java.io.File/createTempFile "ss-mutes" ".edn")
        p (silence/file-mutes (str f))]
    (.delete f)
    (is (= {} ((:read p))) "an absent file reads as no mutes")
    ((:write! p) {me {:until 9 :at 1 :awaiters []}})
    (is (= {me {:until 9 :at 1 :awaiters []}} ((:read p))))
    (spit f "{torn")
    (is (= {} ((:read p))) "a torn file reads as no mutes")
    (io/delete-file f true)))

(deftest a-reseeding-monitor-unsilences-its-caller
  (let [seen (atom nil)
        port {:status (constantly {:snapshot {:path "/h/ss.edn"}})
              :receptor (constantly nil)
              :unsilence! (fn [ids] (reset! seen ids))}
        r (tool/handle-monitor port {:_caller_id me})]
    (is (= [me] @seen))
    (is (string? (get (json/read-str (:text r)) "command")))))

(def ^:private ss-monitor
  "The bb monitor, loaded into this JVM (it is plain clojure.* + JDK)."
  (delay (load-file "bb/hive_agent/ss_monitor.clj") (the-ns 'hive-agent.ss-monitor)))

(defn- mon [sym] (ns-resolve @ss-monitor sym))

(deftest the-monitor-reads-the-mute-file
  (is (= #{me} ((mon 'mute-ids) {:parent me :agents #{"a-ling" other}}))
      "only the monitor's own --parent; --agents (even another coordinator) never mutes it")
  (is (= #{} ((mon 'mute-ids) {:agents #{me}})))
  (is ((mon 'muted-by?) (pr-str {me {:until 9}}) #{me} 5))
  (is (not ((mon 'muted-by?) (pr-str {me {:until 9}}) #{me} 9)) "past :until no longer mutes")
  (is (not ((mon 'muted-by?) (pr-str {other {:until 9}}) #{me} 5)) "another coordinator's mute")
  (is (not ((mon 'muted-by?) "{torn" #{me} 5))))

(deftest a-muted-monitor-holds-then-prints-what-it-held
  (let [n (atom 0) out (atom []) muted (atom true)
        s1 {:sense/class :sense/ask :sense/agent "l1" :sense/text "a" :sense/at 0}
        s2 (assoc s1 :sense/text "b")
        snaps [{:epoch 1 :head 1 :entries [[1 s1]]} {:epoch 1 :head 2 :entries [[1 s1] [2 s2]]}]
        st ((mon 'tail!) {:load! #(get snaps (min @n 1)) :emit! #(swap! out conj %)
                          :sleep! (fn [_] (swap! n inc) (when (= 3 @n) (reset! muted false)))
                          :continue? #(< @n 5) :muted? #(deref muted)}
                         {} false 1)]
    (is (= 1 (count @out)) "nothing printed while muted, nothing lost after")
    (is (re-find #" b$" (first @out)))
    (is (= 2 (:cursor st)))))

(deftest the-contracts-hold-under-instrumentation
  (mi/instrument! {:filters [(mi/-filter-ns 'hive-agent.sixth-sense.silence 'hive-agent.sixth-sense.api)]})
  (try
    (let [ports (stub-ports awaiters)]
      (is (map? (api/silence-wakers! ports {:agent-ids [me] :session-id "s"})))
      (is (map? (api/unsilence-wakers! ports [me])))
      (is (thrown? Exception (api/silence-wakers! ports {:agent-ids "not-a-list"}))))
    (finally (mi/unstrument! {:filters [(mi/-filter-ns 'hive-agent.sixth-sense.silence 'hive-agent.sixth-sense.api)]}))))
