;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.bootstrap.datahike-test
  "Tests for DatahikeBootstrap — persistent slave projection.

   Moved from hive-mcp.swarm.bootstrap.datahike-test (hive-mcp).

   Uses the hive-test trifecta macro (deftest-facets) with :expr golden
   facets to snapshot the observable outcome of each stateful scenario.
   Each scenario runs in its own temp dir (created via
   Files/createTempDirectory) and tears the store down afterwards.

   Scenarios covered:
   - fresh store → load returns []
   - snapshot → load round-trip preserves fields
   - upsert: re-snapshot with new status overwrites
   - forget → removes only the target
   - persistence across two make-datahike-bootstrap instances"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.java.io :as io]
            [hive-test.trifecta :refer [deftest-facets]]
            [hive-agent.loop.grant :as grant]
            [hive-agent.swarm.bootstrap.datahike :as dh]
            [hive-spi.swarm.bootstrap :as proto])
  (:import [java.nio.file Files Path]
           [java.nio.file.attribute FileAttribute]))

;; =============================================================================
;; Helpers (temp dirs, scenario runners)
;; =============================================================================

(defn- tmp-dir
  "Return a unique, NON-EXISTING sub-path under a fresh temp directory.
   Datahike's file backend expects the target directory to NOT exist yet
   (it creates it itself); passing an empty pre-existing dir causes
   `File store already exists at path` on create-database."
  ^String []
  (let [parent (Files/createTempDirectory "hive-swarm-bs-"
                                          (into-array FileAttribute []))]
    (str (.resolve ^java.nio.file.Path parent "db"))))

(defn- delete-recursively!
  "Best-effort recursive delete — tests leave nothing behind."
  [^String path]
  (when path
    (let [f (io/file path)]
      (when (.exists f)
        (doseq [child (reverse (file-seq f))]
          (try (.delete ^java.io.File child) (catch Exception _ nil)))))))

(defn- normalize-slave
  "Strip non-deterministic keys so golden snapshots are stable.
   entity->slave hands back :snapshot-at (a wall-clock instant), so the
   goldens keep only the deterministic fields."
  [slave]
  (-> slave
      (select-keys [:slave-id :name :status :depth :cwd :project-id :parent-id])))

(defn- sort-slaves [xs]
  (->> xs (map normalize-slave) (sort-by :slave-id) vec))

(defn- run-scenario
  "Execute a scenario function against a fresh DatahikeBootstrap in a
   scratch directory. Returns the scenario's result. Cleans up always."
  [scenario-fn]
  (let [dir (tmp-dir)]
    (try
      (scenario-fn dir)
      (finally
        (delete-recursively! dir)))))

;; =============================================================================
;; Scenario 1 — fresh store: load returns []
;; =============================================================================

(deftest-facets fresh-store-loads-empty
  identity
  {:type :golden
   :path "test/golden/swarm/bootstrap/fresh-store-loads-empty.edn"
   :expr (hive-agent.swarm.bootstrap.datahike-test/run-scenario
           (fn [dir]
             (let [bs (dh/make-datahike-bootstrap {:db-path dir})]
               (try
                 {:loaded (vec (proto/-load-slaves bs))}
                 (finally (proto/-close! bs))))))})

;; =============================================================================
;; Scenario 2 — snapshot → load round-trip
;; =============================================================================

(deftest-facets snapshot-load-roundtrip
  identity
  {:type :golden
   :path "test/golden/swarm/bootstrap/snapshot-load-roundtrip.edn"
   :expr (hive-agent.swarm.bootstrap.datahike-test/run-scenario
           (fn [dir]
             (let [bs (dh/make-datahike-bootstrap {:db-path dir})]
               (try
                 (proto/-snapshot-slave! bs "ling-1"
                                         {:name "worker-1"
                                          :status :idle
                                          :depth 1
                                          :cwd "/tmp/proj-a"
                                          :project-id "proj-a"
                                          :parent-id "root"})
                 (hive-agent.swarm.bootstrap.datahike-test/sort-slaves
                   (proto/-load-slaves bs))
                 (finally (proto/-close! bs))))))})

;; =============================================================================
;; Scenario 3 — upsert: second snapshot with different status wins
;; =============================================================================

(deftest-facets upsert-latest-status-wins
  identity
  {:type :golden
   :path "test/golden/swarm/bootstrap/upsert-latest-status-wins.edn"
   :expr (hive-agent.swarm.bootstrap.datahike-test/run-scenario
           (fn [dir]
             (let [bs (dh/make-datahike-bootstrap {:db-path dir})]
               (try
                 (proto/-snapshot-slave! bs "ling-X"
                                         {:name "x" :status :idle
                                          :depth 1 :cwd "/tmp/x"
                                          :project-id "p-x"})
                 (proto/-snapshot-slave! bs "ling-X"
                                         {:name "x" :status :working
                                          :depth 1 :cwd "/tmp/x"
                                          :project-id "p-x"})
                 (hive-agent.swarm.bootstrap.datahike-test/sort-slaves
                   (proto/-load-slaves bs))
                 (finally (proto/-close! bs))))))})

;; =============================================================================
;; Scenario 4 — forget removes only the target
;; =============================================================================

(deftest-facets forget-removes-target-only
  identity
  {:type :golden
   :path "test/golden/swarm/bootstrap/forget-removes-target-only.edn"
   :expr (hive-agent.swarm.bootstrap.datahike-test/run-scenario
           (fn [dir]
             (let [bs (dh/make-datahike-bootstrap {:db-path dir})]
               (try
                 (proto/-snapshot-slave! bs "keep-1"
                                         {:name "keep" :status :idle
                                          :depth 1 :cwd "/k" :project-id "p"})
                 (proto/-snapshot-slave! bs "drop-1"
                                         {:name "drop" :status :idle
                                          :depth 1 :cwd "/d" :project-id "p"})
                 (proto/-forget-slave! bs "drop-1")
                 (hive-agent.swarm.bootstrap.datahike-test/sort-slaves
                   (proto/-load-slaves bs))
                 (finally (proto/-close! bs))))))})

;; =============================================================================
;; Scenario 5 — persistence across two bootstrap instances on the same dir
;;
;; The whole point of "bootstrap": the durable projection must survive a
;; process restart. We simulate that by closing the first record and
;; opening a second against the same path.
;; =============================================================================

(deftest-facets persists-across-instances
  identity
  {:type :golden
   :path "test/golden/swarm/bootstrap/persists-across-instances.edn"
   :expr (hive-agent.swarm.bootstrap.datahike-test/run-scenario
           (fn [dir]
             ;; Process 1: write then close
             (let [bs1 (dh/make-datahike-bootstrap {:db-path dir})]
               (try
                 (proto/-snapshot-slave! bs1 "persist-1"
                                         {:name "persisted" :status :idle
                                          :depth 2 :cwd "/tmp/persist"
                                          :project-id "proj-persist"
                                          :parent-id "root"})
                 (finally (proto/-close! bs1))))
             ;; Process 2: reopen, read what Process 1 wrote
             (let [bs2 (dh/make-datahike-bootstrap {:db-path dir})]
               (try
                 (hive-agent.swarm.bootstrap.datahike-test/sort-slaves
                   (proto/-load-slaves bs2))
                 (finally (proto/-close! bs2))))))})

(deftest load-hands-back-snapshot-at
  (testing "a persisted row carries its snapshot instant back as :snapshot-at"
    (let [before (java.util.Date.)
          [row]  (run-scenario
                   (fn [dir]
                     (let [bs (dh/make-datahike-bootstrap {:db-path dir})]
                       (try
                         (proto/-snapshot-slave! bs "snap-1"
                                                 {:name "s" :status :working
                                                  :depth 1 :cwd "/tmp/s"
                                                  :project-id "p-s"})
                         (vec (proto/-load-slaves bs))
                         (finally (proto/-close! bs))))))]
      (is (= "snap-1" (:slave-id row)))
      (is (instance? java.util.Date (:snapshot-at row)))
      (is (not (.before ^java.util.Date (:snapshot-at row) before))))))

(defn- in-store
  "Open the store in DIR, call F with the bootstrap, close it."
  [dir f]
  (let [bs (dh/make-datahike-bootstrap {:db-path dir})]
    (try (f bs) (finally (proto/-close! bs)))))

(defn- authority-by-id
  "{slave-id authority-keys-as-loaded} of the store in DIR, opened anew."
  [dir]
  (in-store dir #(into {} (map (juxt :slave-id (fn [row] (select-keys row [:spawned-by :grant :unrestricted?]))))
                       (proto/-load-slaves %))))

(deftest authority-survives-a-restart
  (let [grant {:tools ["memory:search"] "max_depth" 1 :may-spawn? false}
        rows  {"held" {:spawned-by "coordinator:a" :grant grant}
               "free" {:spawned-by "lead:bb" :unrestricted? true}
               "root" {:spawned-by "" :unrestricted? true}
               "none" {}}]
    (run-scenario
     (fn [dir]
       (in-store dir #(doseq [[id authority] rows]
                        (proto/-snapshot-slave! % id (merge {:name id :status :idle :depth 1} authority))))
       (testing "each row comes back as it was written, an absent field absent"
         (is (= rows (authority-by-id dir))))
       (testing "a snapshot that names no authority leaves the stored one"
         (in-store dir #(proto/-snapshot-slave! % "held" {:status :working}))
         (is (= {:spawned-by "coordinator:a" :grant grant} (get (authority-by-id dir) "held"))))
       (testing "a name used again does not keep the old grant, nor the old freedom"
         (in-store dir #(do (proto/-snapshot-slave! % "held" {:spawned-by "coordinator:b" :unrestricted? true})
                            (proto/-snapshot-slave! % "free" {:spawned-by "coordinator:b" :grant grant})))
         (is (= {"held" {:spawned-by "coordinator:b" :unrestricted? true}
                 "free" {:spawned-by "coordinator:b" :grant grant}}
                (select-keys (authority-by-id dir) ["held" "free"]))))))))

(deftest a-store-from-before-the-authority-fields-opens-and-reads
  (let [new-attrs #{:slave/spawned-by :slave/grant :slave/unrestricted?}
        old-row   {:name "old" :status :idle :depth 1 :cwd "/o" :project-id "p" :parent-id "root"}]
    (run-scenario
     (fn [dir]
       (with-redefs [dh/schema (into [] (remove (comp new-attrs :db/ident)) @#'dh/schema)]
         (in-store dir #(proto/-snapshot-slave! % "old" old-row)))
       (testing "the old row reads as before and carries no authority"
         (is (= [(assoc old-row :slave-id "old")] (in-store dir (comp sort-slaves proto/-load-slaves))))
         (is (= {"old" {}} (authority-by-id dir))))
       (testing "and the same store takes the new fields"
         (in-store dir #(proto/-snapshot-slave! % "old" {:spawned-by "lead" :grant {:tools ["memory"]}}))
         (is (= {"old" {:spawned-by "lead" :grant {:tools ["memory"]}}} (authority-by-id dir))))))))

(deftest a-stored-grant-that-does-not-parse-holds-nothing
  (doseq [text ["{:tools [" "all"]]
    (is (= (set (keys grant/dimensions)) (set (keys (#'dh/read-grant text))))
        "every dimension is named: a missing one would be unrestricted")
    (is (= #{#{} false 0} (set (vals (grant/from-wire (#'dh/read-grant text)))))
        "and each holds nothing"))
  (is (nil? (#'dh/read-grant "nil")))
  (is (nil? (#'dh/read-grant nil))))
