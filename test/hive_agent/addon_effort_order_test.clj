;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.addon-effort-order-test
  "The host reads the canonical reasoning-effort levels from its extension
   registry under :reasoning/effort-order, never by naming a hive-agent
   symbol: the addon's extension specs carry that key, and it resolves to
   hive-agent.llm.reasoning/effort-order."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.addon]
            [hive-agent.llm.reasoning :as reasoning]))

(deftest the-spec-set-carries-the-effort-order-key
  (is (some #(= ['hive-agent.llm.reasoning/effort-order :reasoning/effort-order] %)
            @#'hive-agent.addon/extension-specs)))

(deftest the-key-resolves-to-the-canonical-level-vector
  (let [resolved (get (#'hive-agent.addon/resolve-extensions) :reasoning/effort-order)]
    (is (some? resolved) "the key is registered when the namespace resolves")
    (is (= reasoning/effort-order (deref resolved)))
    (is (= [:minimal :low :medium :high :xhigh :max :ultra] (deref resolved)))))
