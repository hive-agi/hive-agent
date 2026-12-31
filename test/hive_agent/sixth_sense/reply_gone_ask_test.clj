;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.reply-gone-ask-test
  "`ss reply to=<ask-id>` for an ask the sense log heard but that is no
   longer pending (it timed out in the host, was answered elsewhere, or the
   process restarted) is routed as an ask, never nudged as an agent id
   (an earlier bug report: \"Agent not found: 218e575d-...\").
   The answer names the asker and how to reach it. Every port is injected."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.api :as api]))

(def ask-id "218e575d-c869-466f-bb4c-ab724768436e")

(def heard-ask
  {:agent "codex-till-payment-01a1e142" :parent nil :project "hive"
   :text "Which lane should follow?" :at 1794846186227})

(defn- port [calls known]
  {:pending-ask? #{}
   :expired-ask  (constantly nil)
   :known-ask    (fn [id] (get known id))
   :run-state    (constantly nil)
   :respond!     (fn [id m] (swap! calls conj [:respond id m]) {:ok true :routed :respond})
   :nudge!       (fn [id m] (swap! calls conj [:nudge id m])
                   {:routed :nudge :ok false :error (str "Agent not found: " id)})})

(deftest a-heard-ask-that-is-no-longer-pending-is-never-nudged
  (let [calls (atom [])
        r     (api/reply! (port calls {ask-id heard-ask}) {:to ask-id :message "payment route"})]
    (is (empty? @calls) "nothing is nudged or responded")
    (is (false? (:ok r)))
    (is (= :ask (:routed r)))
    (is (= :reply/ask-gone (:error/type r)))
    (is (= "codex-till-payment-01a1e142" (:agent r)))
    (testing "the error names the ask, the asker and how to reach it"
      (is (str/includes? (:error r) ask-id))
      (is (str/includes? (:error r) "no longer pending"))
      (is (str/includes? (:error r) "codex-till-payment-01a1e142"))
      (is (str/includes? (:error r) "inbox send"))
      (is (str/includes? (:error r) "shout")))
    (testing "and how to continue its work when it already exited"
      (is (str/includes? (:error r) "resume={run_id"))
      (is (str/includes? (:error r) "resume.prompt")))))

(deftest a-gone-ask-names-the-askers-parent-when-it-has-one
  (let [r (api/reply! (port (atom []) {ask-id (assoc heard-ask :parent "coordinator:42")})
                      {:to ask-id :message "x"})]
    (is (= "coordinator:42" (:parent r)))
    (is (str/includes? (:error r) "coordinator:42"))))

(deftest an-unknown-id-says-so-instead-of-agent-not-found
  (let [r (api/reply! (port (atom []) {}) {:to "9d0c7a11-0000-4000-8000-000000000000" :message "x"})]
    (is (false? (:ok r)))
    (is (= :nudge (:routed r)) "an id nobody knows is still tried as an agent id")
    (is (= :reply/unknown-target (:error/type r)))
    (is (str/includes? (:error r) "neither a pending ask"))
    (is (str/includes? (:error r) "ss recent"))))

(deftest an-agent-id-still-nudges
  (let [calls (atom [])
        p     (assoc (port calls {}) :nudge! (fn [id m] (swap! calls conj [:nudge id m]) {:routed :nudge :ok true}))
        r     (api/reply! p {:to "fx-ling" :message "go"})]
    (is (:ok r))
    (is (= [[:nudge "fx-ling" "go"]] @calls))))

(deftest heard-ask-reads-the-ask-sense-by-id-or-detail
  (let [s {:sense/id "a1" :sense/class :sense/ask :sense/agent "ling" :sense/parent "coordinator:7"
           :sense/project "p" :sense/text "q?" :sense/at 5 :sense/detail {:ask-id "a1"}}]
    (is (= {:agent "ling" :parent "coordinator:7" :project "p" :text "q?" :at 5}
           (api/heard-ask [s] "a1")))
    (is (nil? (api/heard-ask [s] "other")))
    (is (nil? (api/heard-ask [(assoc s :sense/class :sense/blocked)] "a1")))))
