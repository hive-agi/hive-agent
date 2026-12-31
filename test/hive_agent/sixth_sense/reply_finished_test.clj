;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.reply-finished-test
  "`ss reply` to a hive-agent ling whose run has ended must not restart it.
   Every port is injected; nothing is redefined."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.swarm.response :as response]))

(defn- port
  "A reply port over `runs` {agent-id run-state}, recording every call."
  [calls runs]
  {:pending-ask? #{"ask-1"}
   :run-state    (fn [id] (get runs id))
   :respond!     (fn [id m] (swap! calls conj [:respond id m]) {:ok true :routed :respond})
   :nudge!       (fn [id m] (swap! calls conj [:nudge id m]) {:ok true :routed :nudge})})

(def ended {:agent "lz-polish" :spawn-mode :hive-agent :live? false
            :registry-status :idle :parent "coordinator:47084"
            :cwd "/tmp/wt-lz-polish"})

(deftest a-reply-to-an-ended-run-is-refused-and-nothing-restarts
  (let [calls (atom [])
        r     (api/reply! (port calls {"lz-polish" ended}) {:to "lz-polish" :message "also fix X"})]
    (is (false? (:ok r)))
    (is (= :refused (:routed r)))
    (is (= :reply/run-ended (:error/type r)))
    (testing "the refusal names the run's state and the parent coordinator"
      (is (= :ended (:run-state r)))
      (is (= :idle (:registry-status r)))
      (is (= "coordinator:47084" (:parent r)))
      (is (re-find #"coordinator:47084" (:error r)))
      (is (re-find #"ended" (:error r))))
    (is (= [] @calls) "no nudge, no dispatch: nothing respawns")))

(deftest a-reply-to-an-ended-run-with-no-parent-still-refuses
  (let [calls (atom [])
        r     (api/reply! (port calls {"orphan" (assoc ended :agent "orphan" :parent nil)})
                          {:to "orphan" :message "hi"})]
    (is (= :reply/run-ended (:error/type r)))
    (is (nil? (:parent r)))
    (is (= [] @calls))))

(deftest a-reply-to-a-live-run-is-delivered
  (let [calls (atom [])
        r     (api/reply! (port calls {"lz-polish" (assoc ended :live? true)})
                          {:to "lz-polish" :message "status?"})]
    (is (true? (:ok r)))
    (is (= [[:nudge "lz-polish" "status?"]] @calls))))

(deftest a-pending-ask-is-answered-whatever-the-run-state
  (let [calls (atom [])]
    (is (= :respond (:routed (api/reply! (port calls {"ask-1" ended}) {:to "ask-1" :message "grant 20"}))))
    (is (= [[:respond "ask-1" "grant 20"]] @calls))))

(deftest a-ling-of-another-spawn-mode-keeps-the-plain-nudge
  (let [calls (atom [])]
    (api/reply! (port calls {"cl-1" (assoc ended :agent "cl-1" :spawn-mode :claude)})
                {:to "cl-1" :message "status?"})
    (is (= [[:nudge "cl-1" "status?"]] @calls))))

(deftest reply-route-is-pure-over-the-run-state
  (is (= :respond (api/reply-route #{"a"} (constantly ended) "a")))
  (is (= :refuse  (api/reply-route #{} (constantly ended) "lz-polish")))
  (is (= :nudge   (api/reply-route #{} (constantly (assoc ended :live? true)) "lz-polish")))
  (is (= :nudge   (api/reply-route #{} (constantly nil) "unknown")))
  (is (= :nudge   (api/reply-route #{} "lz-polish")) "the 2-arity keeps the old answer"))

(deftest slave->run-state-reads-the-registry-row-and-the-live-claim
  (let [row {:slave/id "lz-polish" :slave/status :idle :ling/spawn-mode :hive-agent
             :slave/parent {:slave/id "coordinator:47084"} :slave/cwd "/tmp/wt"}]
    (is (= {:agent "lz-polish" :spawn-mode :hive-agent :live? false
            :registry-status :idle :parent "coordinator:47084" :cwd "/tmp/wt"}
           (api/slave->run-state (constantly false) row)))
    (is (true? (:live? (api/slave->run-state #{"lz-polish"} row))))
    (is (= "coordinator:1" (:parent (api/slave->run-state (constantly false)
                                                          (-> row (dissoc :slave/parent)
                                                              (assoc :slave/parent-id "coordinator:1"))))))
    (is (nil? (api/slave->run-state (constantly false) nil)))))

(deftest a-host-nudge-that-errored-is-not-reported-ok
  (testing "the host's own envelope: hive-mcp mcp-error is flat {:type :text :isError}"
    (let [r (api/nudge-outcome (response/mcp-error "Failed to dispatch: Agent not found: x"))]
      (is (false? (:ok r)))
      (is (= "Failed to dispatch: Agent not found: x" (:error r)))))
  (testing "a wrapped {:content [..]} answer is read too"
    (is (false? (:ok (api/nudge-outcome {:isError true :content [{:type "text" :text "Agent not found: x"}]}))))
    (is (= "Agent not found: x"
           (:error (api/nudge-outcome {:isError true :content [{:type "text" :text "Agent not found: x"}]})))))
  (is (true? (:ok (api/nudge-outcome {:content [{:type "text" :text "{\"success\":true}"}]}))))
  (is (true? (:ok (api/nudge-outcome (response/mcp-json {:success true}))))))

(deftest the-refusal-points-at-a-resuming-spawn-not-a-dispatch
  (let [r (api/run-ended-refusal "lz-polish" (assoc ended :run-id "run-lz-1"))]
    (is (re-find #"agent spawn" (:error r)))
    (is (re-find #"resume=\{run_id: run-lz-1\}" (:error r)))
    (is (not (re-find #"dispatch" (:error r))) "a dispatch to the ended ling is refused too")
    (is (= {:run_id "run-lz-1"} (:resume r))))
  (is (re-find #"resume=\{run_id: <run_id>\}" (:error (api/run-ended-refusal "orphan" {})))))
