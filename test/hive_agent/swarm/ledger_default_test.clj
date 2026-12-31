;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.ledger-default-test
  "The default swarm ledger opens lazily, through its ports, with the host's
   [:services :swarm-ledger] settings, and mounting the addon opens nothing."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as addon-proto]
            [hive-agent.addon :as addon]
            [hive-agent.swarm.ledger.default :as ledger]
            [hive-spi.swarm.ledger :as spi]))

(defn- recording-store
  "An ILedgerStore that only records its appends."
  [appended]
  (reify spi/ILedgerStore
    (append! [_ event] (swap! appended conj event) {:seq (count @appended)})
    (read-since [_ _ _] [])
    (read-time-range [_ _ _ _] [])
    (read-tail [_ _] [])
    (latest-seq [_] (count @appended))
    (close! [_] {:closed? true})))

(defn- with-ports
  "Run (f opened appended) with the ledger re-armed over ports whose :config
   answers CONFIG and whose :make records the opts it was opened with."
  [config f]
  (let [opened   (atom [])
        appended (atom [])]
    (ledger/reset-store!)
    (ledger/set-ports! {:config (constantly config)
                        :make   (fn [opts]
                                  (swap! opened conj opts)
                                  (recording-store appended))})
    (try
      (f opened appended)
      (finally
        (ledger/set-ports! nil)
        (ledger/reset-store!)))))

(deftest store-opts-reads-root-and-retain-window
  (is (= {:stream "swarm" :root "/srv/ledger" :retain-ms 5000}
         (ledger/store-opts {:root "/srv/ledger" :retain-ms 5000})))
  (testing "absent or unusable settings keep the defaults"
    (doseq [cfg [nil {} {:root "" :retain-ms -1} {:retain-ms "soon"} "junk"]]
      (is (= {:stream "swarm" :retain-ms ledger/default-retain-ms}
             (ledger/store-opts cfg))
          (pr-str cfg)))))

(deftest the-first-append-opens-with-the-host-settings
  (with-ports {:root "/srv/ledger" :retain-ms 5000}
    (fn [opened appended]
      (is (false? (ledger/open-attempted?)))
      (ledger/append! {:type :task/completed :payload {:task-id "t1"}})
      (ledger/append! {:type :task/completed :payload {:task-id "t2"}})
      (is (= [{:stream "swarm" :root "/srv/ledger" :retain-ms 5000}] @opened)
          "opened once, on the first append, with :root and :retain-ms")
      (is (= ["t1" "t2"] (mapv (comp :task-id :payload) @appended))))))

(deftest unset-settings-open-with-the-defaults
  (with-ports nil
    (fn [opened _]
      (ledger/append! {:type :task/completed :payload {}})
      (is (= [{:stream "swarm" :retain-ms ledger/default-retain-ms}] @opened)))))

(deftest mounting-the-addon-opens-no-ledger
  (with-ports nil
    (fn [opened _]
      (let [instance (addon/->addon)]
        (try
          (is (:success? (addon-proto/initialize! instance {})))
          (is (false? (ledger/open-attempted?))
              "addon init must not open, load or replay the ledger")
          (is (empty? @opened))
          (finally (addon-proto/shutdown! instance))))
      (is (empty? @opened) "nor does shutdown")
      (ledger/append! {:type :wave/completed :payload {}})
      (is (= 1 (count @opened)) "the first append! is what opens it")
      (is (true? (ledger/open-attempted?))))))
