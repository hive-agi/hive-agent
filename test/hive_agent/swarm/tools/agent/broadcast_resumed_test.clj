;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.tools.agent.broadcast-resumed-test
  "an earlier bug report: lings spawned with resume={run_id} were
   listed as broadcast recipients (the pulse shows them working) and then
   failed with dispatch-refused \"Agent not found\": the host's dispatch
   resolves an id through the registry row, which the resumed ling lacks.
   A ling whose loop is live in this process is reached through that loop,
   under the id it runs as."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.tools.agent.broadcast :as broadcast]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-contracts.agent.ports :as agentic]))

(defn- live-loop [inbox]
  (reify agentic/IAgenticLoop
    (send-message! [_ msg] (swap! inbox conj msg) {:sent? true :queued? true})))

(def rows [{:slave/id "fresh" :slave/parent "coordinator:one"}])

(defn- not-found [id _] {:isError true :text (str "Agent not found: " id)})

(deftest a-resumed-ling-with-no-row-is-reached-through-its-live-loop
  (run-guard/reset-all!)
  (try
    (let [inbox (atom [])
          lp    (live-loop inbox)
          _     (run-guard/claim! "u1-fix" lp (constantly true))
          host  {:all-slaves (constantly rows)
                 :beats      (constantly ["fresh" "u1-fix"])
                 :dispatch   (fn [id _] {:text (json/write-str {:task-id (str "t-" id)})})
                 :nudge      not-found}
          res   (broadcast/handle-broadcast* host {:prompt "update" :_caller_id "coordinator:one"})
          body  (json/read-str (:text res) :key-fn keyword)]
      (is (not (:isError res)) (:text res))
      (is (= ["fresh" "u1-fix"] (:recipient-ids body)))
      (is (= [] (:failed body)))
      (is (= ["update"] @inbox) "queued into the resumed ling's running loop"))
    (finally (run-guard/reset-all!))))

(deftest a-refused-dispatch-falls-back-to-the-live-loop
  (run-guard/reset-all!)
  (try
    (let [inbox (atom [])
          _     (run-guard/claim! "fresh" (live-loop inbox) (constantly true))
          host  {:all-slaves (constantly rows) :dispatch not-found}
          body  (json/read-str (:text (broadcast/handle-broadcast*
                                       host {:prompt "p" :_caller_id "coordinator:one"}))
                               :key-fn keyword)]
      (is (= ["fresh"] (:recipient-ids body)))
      (is (= ["p"] @inbox)))
    (finally (run-guard/reset-all!))))

(deftest no-live-loop-keeps-the-refusal
  (run-guard/reset-all!)
  (let [res (broadcast/handle-broadcast* {:all-slaves (constantly rows) :dispatch not-found}
                                         {:prompt "p" :_caller_id "coordinator:one"})]
    (is (:isError res))
    (is (re-find #"Agent not found: fresh" (:text res)))))
