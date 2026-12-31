;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.reaper-test
  "Boundary tests for the retention reaper: fake list/delete ports prove the
   boundary reaps exactly what the policy says and that dry run deletes
   nothing; the default lister is exercised only against fixture roots this
   test creates itself — never against live or shared store dirs."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.java.io :as io]
            [hive-agent.config :as config]
            [hive-agent.loop.transcript.reaper :as reaper]
            [hive-agent.loop.transcript.retention :as retention])
  (:import [java.io File]))

;; =============================================================================
;; Fixture stores — fake ports, no filesystem at all
;; =============================================================================

(def ^:private now 1000000000000)
(def ^:private windows {:evidence-ms 100000 :scratch-ms 10000})

(defn- fstore [id age]
  {:id id :paths [(str "/fake/" id)] :last-modified-ms (- now age) :fixture? false})

(def ^:private fixture-stores
  "young-evidence, old-evidence, young-scratch, old-scratch."
  [(fstore "wave-aaa-m0" 50)
   (fstore "wave-bbb-m1" 200000)
   (fstore "drone-111-222" 500)
   (fstore "drone-333-444" 50000)])

(defn- fake-list [] fixture-stores)
(defn- fake-now [] now)

;; =============================================================================
;; Dry run is the default
;; =============================================================================

(deftest dry-run-is-the-default-test
  (let [deleted (atom [])]
    (testing "no :dry-run? argument -> reports but deletes nothing"
      (let [result (reaper/sweep-stores! {:list-stores-fn fake-list
                                          :delete-fn      (fn [d] (swap! deleted conj (:id d)))
                                          :now-ms-fn      fake-now
                                          :windows        windows})]
        (is (= [] @deleted))
        (is (true? (:dry-run? result)))
        (is (nil? (:deleted result)) "a dry run must not masquerade as a deletion")
        (is (= 4 (:scanned result)))
        (is (= 2 (:kept result)))
        (is (= 2 (:reaped result)))))
    (testing "explicit :dry-run? true -> same"
      (reaper/sweep-stores! {:list-stores-fn fake-list
                             :delete-fn      (fn [d] (swap! deleted conj (:id d)))
                             :now-ms-fn      fake-now
                             :windows        windows
                             :dry-run?       true})
      (is (= [] @deleted)))))

(deftest armed-sweep-deletes-exactly-the-policy-reap-set-test
  (let [deleted (atom [])
        result  (reaper/sweep-stores! {:list-stores-fn fake-list
                                       :delete-fn      (fn [d] (swap! deleted conj (:id d)))
                                       :now-ms-fn      fake-now
                                       :windows        windows
                                       :dry-run?       false})]
    (is (= ["wave-bbb-m1" "drone-333-444"] @deleted)
        "exactly the stores the policy reaped, in decision order")
    (is (= 2 (:deleted result)))
    (is (false? (:dry-run? result)))
    (testing "the deleted set equals the policy's reap set, recomputed independently"
      (let [policy-reaped (->> (retention/reap-decisions fixture-stores now windows)
                               (filter #(= :reap (:action %)))
                               (mapv :id))]
        (is (= policy-reaped @deleted))))))

;; =============================================================================
;; Default lister — against fixture roots this test creates, never live dirs
;; =============================================================================

(def ^:private tmp-root
  (str (System/getProperty "java.io.tmpdir")
       "/hive-agent-reaper-test-" (System/nanoTime)))

(defn- mkdirs [^String path] (.mkdirs (io/file path)))

(defn- touch [^String path]
  (spit path "x")
  path)

(defn- rm-rf [^File f]
  (when (.isDirectory f) (doseq [c (.listFiles f)] (rm-rf c)))
  (.delete f))

(defn fixture-tree-fixture [f]
  ;; datalevin root: <dl>/global/wave-fix-m0, <dl>/hive/drone-999-888
  (mkdirs (str tmp-root "/dl/global/wave-fix-m0"))
  (mkdirs (str tmp-root "/dl/hive/drone-999-888"))
  ;; jsonl scratch root: drone-999-888.jsonl + fork sidecar, legacy datahike dir
  (mkdirs (str tmp-root "/jsonl/datahike/wave-fix-m0"))
  (touch (str tmp-root "/jsonl/drone-999-888.jsonl"))
  (touch (str tmp-root "/jsonl/drone-999-888.jsonl.fork-2"))
  (touch (str tmp-root "/jsonl/probe-dl-1.jsonl"))
  (f)
  (rm-rf (io/file tmp-root)))

(use-fixtures :once fixture-tree-fixture)

(deftest list-stores-on-disk-groups-artifacts-by-store-id-test
  (let [stores  (reaper/list-stores-on-disk {:datalevin-root (str tmp-root "/dl")
                                             :jsonl-dir      (str tmp-root "/jsonl")})
        by-id   (into {} (map (juxt :id identity)) stores)]
    (testing "one descriptor per store id across the three backend roots"
      (is (= #{"wave-fix-m0" "drone-999-888" "probe-dl-1"}
             (set (keys by-id)))))
    (testing "wave store owns its datalevin dir AND its legacy datahike dir"
      (is (= #{(str tmp-root "/dl/global/wave-fix-m0")
               (str tmp-root "/jsonl/datahike/wave-fix-m0")}
             (set (get-in by-id ["wave-fix-m0" :paths])))))
    (testing "drone store owns jsonl file, fork sidecar, and datalevin dir"
      (is (= #{(str tmp-root "/jsonl/drone-999-888.jsonl")
               (str tmp-root "/jsonl/drone-999-888.jsonl.fork-2")
               (str tmp-root "/dl/hive/drone-999-888")}
             (set (get-in by-id ["drone-999-888" :paths])))))
    (testing "last-modified-ms is the newest mtime across the artifacts"
      (is (pos? (get-in by-id ["drone-999-888" :last-modified-ms]))))
    (testing "missing roots enumerate as empty, no throw"
      (is (= [] (reaper/list-stores-on-disk {:datalevin-root (str tmp-root "/nope")
                                             :jsonl-dir      (str tmp-root "/nope")}))))))

(deftest list-stores-on-disk-marks-fixture-roots-test
  (let [stores (reaper/list-stores-on-disk {:datalevin-root (str tmp-root "/dl")
                                            :jsonl-dir      (str tmp-root "/jsonl")
                                            :fixture-roots  [(str tmp-root "/jsonl/datahike")]})]
    (testing "a store with any artifact under the fixture root is a fixture"
      (is (true? (:fixture? (first (filter #(= "wave-fix-m0" (:id %)) stores))))))
    (testing "stores entirely outside fixture roots are not fixtures"
      (is (false? (:fixture? (first (filter #(= "drone-999-888" (:id %)) stores)))))
      (is (false? (:fixture? (first (filter #(= "probe-dl-1" (:id %)) stores))))))
    (testing "fixture marking feeds the classifier: a wave id in a fixture is scratch"
      (is (= {:kind :scratch :grammar :test-fixture}
             (retention/classify-store
               (first (filter #(= "wave-fix-m0" (:id %)) stores))))))))

(deftest list-stores-on-disk-marks-card-linked-and-coordinator-stores-test
  (let [named-card (str tmp-root "/cards/dl/hive/rs2-i4a-ling")
        named-bare (str tmp-root "/cards/dl/hive/rs2-other-ling")
        coord      (str tmp-root "/cards/dl/hive/coordinator:b453dc4c")]
    (mkdirs named-card) (mkdirs named-bare) (mkdirs coord)
    (spit (str named-card "/" @(requiring-resolve 'hive-agent.loop.transcript.layout/card-marker-name))
          "20261206143627-3ea451b0")
    (let [stores (reaper/list-stores-on-disk {:datalevin-root (str tmp-root "/cards/dl")
                                              :jsonl-dir      (str tmp-root "/cards/none")})
          by-id  (into {} (map (juxt :id identity)) stores)]
      (is (true? (get-in by-id ["rs2-i4a-ling" :card-linked?])) "the marker is read without opening the store")
      (is (false? (get-in by-id ["rs2-other-ling" :card-linked?])))
      (is (= {:kind :evidence :grammar :card-linked} (retention/classify-store (by-id "rs2-i4a-ling"))))
      (is (= {:kind :scratch :grammar nil} (retention/classify-store (by-id "rs2-other-ling"))))
      (is (= {:kind :evidence :grammar :coordinator-session}
             (retention/classify-store (by-id "coordinator:b453dc4c")))))))

(deftest an-entry-naming-a-card-makes-its-store-evidence-end-to-end-test
  (let [mk       (requiring-resolve 'hive-agent.loop.transcript.datalevin-store/make-store)
        register (requiring-resolve 'hive-agent.loop.transcript.handlers/register-store!)
        append!  (requiring-resolve 'hive-agent.loop.transcript.handlers/handle-transcript-append!)
        close!   (requiring-resolve 'hive-agent.loop.transcript.handlers/handle-transcript-close!)
        q        (requiring-resolve 'hive-agent.loop.transcript.store/query-by-agent)
        root     (str tmp-root "/e2e/dl")
        res      (mk {:agent-id "named-ling-e2e" :project-id "hive" :root root})]
    (if-not (contains? res :ok)
      (is true "datalevin not on the classpath")
      (let [store (:ok res)]
        (register "named-ling-e2e" store)
        (append! {:agent-id "named-ling-e2e" :turn 1 :role :assistant :content "done"
                  :kanban-task-id "20261206143627-3ea451b0"})
        (is (= ["20261206143627-3ea451b0"]
               (mapv :transcript/kanban-task-id (:ok (q store "named-ling-e2e"))))
            "the entry is persisted with the card")
        (close! {:agent-id "named-ling-e2e"})
        (let [d (first (filter #(= "named-ling-e2e" (:id %))
                               (reaper/list-stores-on-disk {:datalevin-root root
                                                            :jsonl-dir (str tmp-root "/e2e/none")})))]
          (is (true? (:card-linked? d)))
          (is (= :evidence (:kind (retention/classify-store d)))))))))

(deftest the-armed-flag-is-a-boolean-on-every-path-test
  ;; The env var is the test JVM's own; whatever it holds, the answer is a
  ;; boolean, never the matched string the old resolver returned.
  (let [armed? (fn [cfg]
                 (with-redefs [config/config-edn-value (fn [_] cfg)]
                   (config/resolve-transcript-retention-armed?)))]
    (is (true? (armed? true)))
    (is (false? (armed? false)))
    (is (boolean? (armed? nil)) "unset config: the env path, a boolean")
    (is (boolean? (armed? "yes")) "a non-boolean config value falls to the env path, a boolean")))

(deftest delete-store-removes-every-artifact-test
  (let [victim-dir (str tmp-root "/victim/wave-gone-m0")
        victim-jsonl (str tmp-root "/victim/wave-gone-m0.jsonl")]
    (mkdirs victim-dir)
    (touch (str victim-dir "/data"))
    (touch victim-jsonl)
    (reaper/delete-store! {:id "wave-gone-m0" :paths [victim-dir victim-jsonl]
                           :last-modified-ms 0})
    (is (not (.exists (io/file victim-dir))))
    (is (not (.exists (io/file victim-jsonl))))))

;; =============================================================================
;; Periodic tick — interval gate + armed flag
;; =============================================================================

(deftest retention-tick-gating-test
  (reaper/reset-tick-clock!)
  (let [runs (atom 0)
        opts {:list-stores-fn (fn [] (swap! runs inc) fixture-stores)
              :delete-fn      (fn [_] (throw (ex-info "must never delete in this test" {})))
              :now-ms-fn      fake-now
              :windows        windows
              :interval-ms    60000}]
    (testing "first tick runs as a dry run when unarmed (default)"
      (let [result (reaper/retention-tick! opts)]
        (is (= 1 @runs))
        (is (true? (:dry-run? result)))
        (is (nil? (:deleted result)))))
    (testing "a tick inside the interval is skipped and lists nothing"
      (is (= {:skipped :within-interval} (reaper/retention-tick! opts)))
      (is (= 1 @runs)))
    (testing "past the interval the tick runs again"
      ;; the clock advanced 60001ms, so the young scratch store (age 500)
      ;; crosses the scratch window too: reaped = old-evidence + both scratch
      (let [later (assoc opts :now-ms-fn (fn [] (+ now 60001)))]
        (is (= 3 (:reaped (reaper/retention-tick! later))))
        (is (= 2 @runs))))))
