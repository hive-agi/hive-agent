;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.catchup.persona-lens-test
  "Unit tests for the :catchup/persona-lens provider — the per-caller opaque
   lens resolver hive-mcp's catchup seam invokes as (fn caller-id project-id).
   The provider is a pure read of the registry atom; it does NOT coerce the
   lens (that is hive-knowledge.catchup.lens' job at the :catchup/lens seam)."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.catchup.persona-lens :as pl]))

(use-fixtures :each
  (fn [t]
    (reset! pl/registry {})
    (try (t) (finally (reset! pl/registry {})))))

(deftest empty-registry-is-noop
  (testing "no lens registered => provider returns nil for any caller (inert seam)"
    (is (nil? (pl/provider "coordinator" "hive")))
    (is (nil? (pl/provider "ling-abc" nil)))))

(deftest exact-caller-match
  (testing "registered caller-id => its opaque lens EDN, verbatim; others unaffected"
    (let [lens {:priority-tags #{"security" "auth"} :source :persona}]
      (is (= lens (pl/register-persona-lens! "ling-sec" lens)))   ;; returns the lens
      (is (= lens (pl/provider "ling-sec" "hive")))
      (is (nil? (pl/provider "ling-other" "hive"))))))

(deftest default-fallback
  (testing ":default entry applies to callers with no exact match; exact wins"
    (let [dflt  {:priority-tags #{"general"} :source :persona}
          exact {:priority-tags #{"kg"} :source :persona}]
      (pl/register-persona-lens! :default dflt)
      (pl/register-persona-lens! "ling-kg" exact)
      (is (= exact (pl/provider "ling-kg" "hive")))        ;; exact beats default
      (is (= dflt  (pl/provider "ling-anon" "hive"))))))   ;; fallback for the rest

(deftest base-id-lens-resolves-from-session-suffixed-caller
  (testing "a lens registered under the bare agent id serves \"<agent-id>:<session>\" callers, ahead of :default"
    (let [base {:caps {:decisions 2}}
          dflt {:caps {:decisions 9}}]
      (pl/register-persona-lens! "ling-x" base)
      (pl/register-persona-lens! :default dflt)
      (is (= base (pl/provider "ling-x:12345" "hive")))
      (is (= base (pl/provider "ling-x:3f9a0c1e" "hive")))
      (is (= {:caps {:decisions 2}} (pl/bundle-profile "ling-x:12345" "hive"))))))

(deftest raw-caller-lens-wins-over-base-lens
  (testing "an exact registration for the suffixed id beats the base-id lens and :default"
    (let [raw  {:caps {:decisions 1}}
          base {:caps {:decisions 2}}]
      (pl/register-persona-lens! "ling-x:12345" raw)
      (pl/register-persona-lens! "ling-x" base)
      (pl/register-persona-lens! :default {:caps {:decisions 9}})
      (is (= raw (pl/provider "ling-x:12345" "hive")))
      (is (= base (pl/provider "ling-x:67890" "hive"))))))

(deftest default-applies-only-when-no-key-matches
  (testing ":default serves a suffixed caller whose raw and base ids are both unregistered"
    (let [dflt {:caps {:decisions 9}}]
      (pl/register-persona-lens! "ling-x" {:caps {:decisions 2}})
      (is (nil? (pl/provider "ling-y:12345" "hive")))
      (pl/register-persona-lens! :default dflt)
      (is (= dflt (pl/provider "ling-y:12345" "hive")))
      (is (= dflt (pl/provider "ling-y" "hive"))))))

(deftest non-session-suffix-does-not-fall-back-to-base
  (testing "a suffix without a session-id shape keeps the id whole, so the base lens is not consulted"
    (let [dflt {:caps {:decisions 9}}]
      (pl/register-persona-lens! "hive" {:caps {:decisions 2}})
      (pl/register-persona-lens! "ling-x" {:caps {:decisions 2}})
      (is (nil? (pl/provider "hive:mcp" "hive")))
      (is (nil? (pl/provider "ling-x:3F9A0C1E" "hive")))
      (is (nil? (pl/provider "ling-x:3f9a0c" "hive")))
      (pl/register-persona-lens! :default dflt)
      (is (= dflt (pl/provider "hive:mcp" "hive"))))))

(deftest nil-caller-resolves-as-coordinator
  (testing "a nil caller id is the coordinator, per hive-dsl.context.identity"
    (let [coord {:caps {:decisions 3}}]
      (pl/register-persona-lens! "coordinator" coord)
      (is (= coord (pl/provider nil "hive")))
      (is (= coord (pl/provider "coordinator:947426" "hive"))))))

(deftest unregister-restores-noop
  (testing "unregister drops the lens; provider falls back to nil"
    (pl/register-persona-lens! "ling-x" {:priority-tags #{"x"}})
    (is (some? (pl/provider "ling-x" "hive")))
    (is (nil? (pl/unregister-persona-lens! "ling-x")))
    (is (nil? (pl/provider "ling-x" "hive")))))

(deftest registration-normalizes-tag-collections-only
  (testing "tag collections become sets, a string :source becomes a keyword, other keys stay opaque"
    (let [raw {:anything "goes" :priority-tags ["not-even-a-set"] :source "persona"}]
      (is (= {:anything "goes" :priority-tags #{"not-even-a-set"} :source :persona}
             (pl/register-persona-lens! "ling-raw" raw)))
      (is (= {:anything "goes" :priority-tags #{"not-even-a-set"} :source :persona}
             (pl/provider "ling-raw" "hive")))))
  (testing "a non-map lens is refused at registration"
    (is (thrown? clojure.lang.ExceptionInfo
                 (pl/register-persona-lens! "ling-bad" ["not" "a" "map"])))
    (is (nil? (pl/provider "ling-bad" "hive")))))
