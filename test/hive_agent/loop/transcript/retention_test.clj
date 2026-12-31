;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.retention-test
  "Classifier table over every id grammar (plus ids that match nothing) and
   window-boundary tests for the pure reap policy. No disk, no clock."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [hive-agent.loop.transcript.retention :as retention]))

;; =============================================================================
;; Classifier — table over every grammar, plus non-matching ids
;; =============================================================================

(def ^:private classification-table
  "store-id -> expected {:kind :grammar}. One row per grammar, plus rows for
   ids that match NOTHING (default scratch) and the precedence row (a drone
   id carrying a kanban card id is evidence — first grammar wins)."
  [;; evidence: wave member stores
    ["wave-3f2a1b9c-m0" :evidence :wave-run]
    ["wave-3f2a1b9c-m12" :evidence :wave-run]
    ;; evidence: DAG-wave task stores
    ["swarm-dag--carto-hcr-make-lsp-mcp-sideca-1784724950159" :evidence :swarm-dag-task]
    ["swarm-dag--arch-unified-id-bearing-store-1784725708549" :evidence :swarm-dag-task]
    ;; evidence: any id carrying a kanban card id
    ["forja-hl-20260722144902-68bdcb3d" :evidence :kanban-card]
    ["run-20260914003906-003f7cfc-m2" :evidence :kanban-card]
    ;; precedence: a drone id that also carries a card id is correlated
    ["drone-20260722144902-68bdcb3d-4" :evidence :kanban-card]
    ;; evidence: an ingested coordinator session
    ["coordinator:b453dc4c" :evidence :coordinator-session]
    ["coordinator:8ea42467" :evidence :coordinator-session]
    ;; a coordinator-shaped id that is not hex stays unclassified
    ["coordinator:alice" :scratch nil]
    ;; scratch: a named ling id carries no card, so by id alone it is scratch
    ["rs2-s3-exchange-store" :scratch nil]
    ;; scratch: bare drone with no run correlation
    ["drone-1784724280173-8153" :scratch :bare-drone]
    ["drone-1784728816105-148" :scratch :bare-drone]
    ;; scratch: ids that match nothing
    ["agent-1789431543439-7548" :scratch nil]
    ["a2a-alice" :scratch nil]
    ["default-model-smoke" :scratch nil]
    ["random" :scratch nil]
   ["" :scratch nil]])

(deftest classify-store-table-test
  (doseq [[id want-kind want-grammar] classification-table]
    (testing (str "id: " (pr-str id))
      (is (= {:kind want-kind :grammar want-grammar}
             (retention/classify-store {:id id :paths [] :last-modified-ms 0}))))))

(deftest classify-store-fixture-test
  (testing "a store under a test fixture is scratch even when its id is evidence-shaped"
    (is (= {:kind :scratch :grammar :test-fixture}
           (retention/classify-store {:id "wave-3f2a1b9c-m0" :paths [] :last-modified-ms 0
                                      :fixture? true}))))
  (testing "absent or false :fixture? leaves the id grammar in charge"
    (is (= :evidence (:kind (retention/classify-store {:id "wave-x-m0" :paths [] :last-modified-ms 0}))))
    (is (= :evidence (:kind (retention/classify-store {:id "wave-x-m0" :paths [] :last-modified-ms 0
                                                       :fixture? false}))))))

(deftest a-store-that-served-a-card-is-evidence-whatever-its-id-test
  (testing "a named ling WITH a card: evidence, decided by the card link"
    (is (= {:kind :evidence :grammar :card-linked}
           (retention/classify-store {:id "rs2-i4a-run-card-ingest" :paths [] :last-modified-ms 0
                                      :card-linked? true}))))
  (testing "a named ling WITHOUT a card: scratch, as before"
    (is (= {:kind :scratch :grammar nil}
           (retention/classify-store {:id "rs2-i4a-run-card-ingest" :paths [] :last-modified-ms 0
                                      :card-linked? false}))))
  (testing "a coordinator session id: evidence by its grammar"
    (is (= {:kind :evidence :grammar :coordinator-session}
           (retention/classify-store {:id "coordinator:b453dc4c" :paths [] :last-modified-ms 0}))))
  (testing "a fixture stays scratch even when card-linked"
    (is (= :scratch (:kind (retention/classify-store {:id "x" :paths [] :last-modified-ms 0
                                                      :fixture? true :card-linked? true})))))
  (testing "the reap windows follow: a day-old card-linked ling is kept, a cardless one reaped"
    (let [now 1000000000000
          w   {:evidence-ms 100000 :scratch-ms 10000}
          ds  (retention/reap-decisions
               [{:id "named-a" :paths [] :last-modified-ms (- now 50000) :card-linked? true}
                {:id "named-b" :paths [] :last-modified-ms (- now 50000)}
                {:id "coordinator:0123abcd" :paths [] :last-modified-ms (- now 50000)}]
               now w)]
      (is (= [:keep :reap :keep] (mapv :action ds)))
      (is (every? #(m/validate retention/ReapDecision %) ds)))))

(deftest id-grammars-are-data-test
  (testing "every grammar entry declares an id, a kind, a pattern and a description"
    (is (seq retention/id-grammars))
    (doseq [g retention/id-grammars]
      (is (keyword? (:grammar/id g)))
      (is (m/validate retention/StoreKind (:grammar/kind g)))
      (is (instance? java.util.regex.Pattern (:grammar/pattern g)))
      (is (string? (:grammar/description g))))))

(tc/defspec classify-always-yields-a-store-kind 200
  (prop/for-all [id gen/string]
    (let [{:keys [kind grammar]} (retention/classify-store {:id id :paths [] :last-modified-ms 0})]
      (and (m/validate retention/StoreKind kind)
           (or (nil? grammar) (keyword? grammar))))))

;; =============================================================================
;; Default windows
;; =============================================================================

(deftest default-windows-test
  (is (= (* 30 24 60 60 1000) retention/default-evidence-window-ms))
  (is (= (* 24 60 60 1000) retention/default-scratch-window-ms))
  (is (= {:evidence-ms retention/default-evidence-window-ms
          :scratch-ms  retention/default-scratch-window-ms}
         retention/default-windows)))

;; =============================================================================
;; Reap policy — window boundary: exactly at, one second inside, one second out
;; =============================================================================

(def ^:private now 1000000000000)
(def ^:private windows {:evidence-ms 100000 :scratch-ms 10000})

(defn- store
  ([id age] (store id age false))
  ([id age fixture?]
   {:id id :paths [(str "/stores/" id)]
    :last-modified-ms (- now age)
    :fixture? fixture?}))

(defn- decision-for [id age]
  (first (retention/reap-decisions [(store id age)] now windows)))

(deftest evidence-window-boundary-test
  (let [w (:evidence-ms windows)]
    (testing "one second inside the window -> keep"
      (is (= :keep (:action (decision-for "wave-x-m0" (- w 1000))))))
    (testing "exactly at the window -> keep (expires strictly AFTER the window)"
      (is (= :keep (:action (decision-for "wave-x-m0" w)))))
    (testing "one second outside the window -> reap"
      (let [d (decision-for "wave-x-m0" (+ w 1000))]
        (is (= :reap (:action d)))
        (is (= :older-than-window (:reason d)))
        (is (= :evidence (:kind d)))))))

(deftest scratch-window-boundary-test
  (let [w (:scratch-ms windows)]
    (testing "one second inside the window -> keep"
      (is (= :keep (:action (decision-for "drone-1-2" (- w 1000))))))
    (testing "exactly at the window -> keep"
      (is (= :keep (:action (decision-for "drone-1-2" w)))))
    (testing "one second outside the window -> reap"
      (let [d (decision-for "drone-1-2" (+ w 1000))]
        (is (= :reap (:action d)))
        (is (= :older-than-window (:reason d)))
        (is (= :scratch (:kind d)))))))

(deftest decisions-validate-against-schema-test
  (let [stores   [(store "wave-x-m0" 50)
                  (store "drone-1-2" 50000)
                  (store "forja-hl-20260722144902-68bdcb3d" 200000)
                  (store "wave-y-m3" 0 true)]
        decisions (retention/reap-decisions stores now windows)]
    (is (every? #(m/validate retention/ReapDecision %) decisions))
    (testing "verdicts follow kind + age, order preserved"
      (is (= [["wave-x-m0" :keep :evidence]
              ["drone-1-2" :reap :scratch]
              ["forja-hl-20260722144902-68bdcb3d" :reap :evidence]
              ["wave-y-m3" :keep :scratch]]
             (mapv (juxt :id :action :kind) decisions))))
    (testing "a keep decision reports :within-window"
      (is (= :within-window (:reason (first decisions)))))))
