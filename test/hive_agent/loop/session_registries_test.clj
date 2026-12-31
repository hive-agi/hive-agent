;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.session-registries-test
  "A backend rebuilt under the same id (a hive.agent remount) reaches the
   sessions its predecessor registered."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.session-registries :as shared]
            [hive-agent.loop.session-registry :as sreg]))

(defn- opts [tag aborted]
  {:terminal?-fn (constantly false)
   :abort-fn     (fn [loop] (swap! aborted conj [tag loop]))
   :release-fn   (fn [_] nil)
   :name         (str "shared-test-" tag)})

(deftest a-rebuilt-backend-sees-its-predecessors-sessions
  (let [id      (keyword (str "shared-test-" (System/nanoTime)))
        aborted (atom [])]
    (try
      (let [first-reg  (shared/shared-session-registry id (opts :first aborted))
            _          (sreg/register! first-reg "ling-1" ::loop-1)
            second-reg (shared/shared-session-registry id (opts :second aborted))]
        (is (= ::loop-1 (sreg/find-session second-reg "ling-1"))
            "the session registered through the first backend is found through the second")
        (testing "the rebuilt backend's teardown fns are the ones used from now on"
          (sreg/register! second-reg "ling-2" ::loop-2)
          (sreg/deregister! second-reg "ling-1")
          (is (= [[:second ::loop-1]] @aborted))))
      (testing "another backend id is isolated"
        (let [other (shared/shared-session-registry (keyword (str (name id) "-other")) (opts :other aborted))]
          (is (nil? (sreg/find-session other "ling-2")))))
      (testing "forget! starts the next call from an empty registry"
        (shared/forget! id)
        (is (nil? (sreg/find-session (shared/shared-session-registry id (opts :third aborted)) "ling-2"))))
      (finally
        (shared/forget! id)
        (shared/forget! (keyword (str (name id) "-other")))))))
