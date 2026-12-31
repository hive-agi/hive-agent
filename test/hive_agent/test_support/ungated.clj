;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.test-support.ungated
  "For tests whose lings are only names: the host refuses the calls of a ling
   that has no registry row, so the grant gate is left out of them."
  (:require [hive-agent.tools.grant-gate :as grant-gate]))

(defn without-grant-gate
  "A clojure.test fixture: run F as on a host that judges no grant."
  [f]
  (with-redefs [grant-gate/host-refusal-fn (constantly nil)] (f)))
