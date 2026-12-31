;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.card-marker-test
  "The card marker is written for every store kind that has a location on
   disk (Datalevin dir, Datahike dir, JSONL file, a split store through its
   structural half), from the one append path every recorded entry takes
   (handlers/handle-transcript-append!), and the retention listing reads it
   back for each kind. Every store lives under a temp root this test makes."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.transcript.card-marker :as marker]
            [hive-agent.loop.transcript.handlers :as handlers]
            [hive-agent.loop.transcript.jsonl-writer :as jsonl]
            [hive-agent.loop.transcript.reaper :as reaper]
            [hive-agent.loop.transcript.retention :as retention]
            [hive-agent.loop.transcript.split-store :as split]
            [hive-agent.loop.transcript.store :as tstore]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log])
  (:import [java.io File]))

(def ^:private card "20261206162704-44594b7b")

(def ^:private tmp-root
  (str (System/getProperty "java.io.tmpdir") "/hive-agent-card-marker-test-" (System/nanoTime)))

(defn- rm-rf [^File f]
  (when (.isDirectory f) (doseq [c (.listFiles f)] (rm-rf c)))
  (.delete f))

(use-fixtures :once (fn [f] (try (f) (finally (rm-rf (io/file tmp-root))))))

(defn- append-carded!
  "Register `store` for `agent-id`, append one carded entry through the
   handlers' append path, deregister without closing (the caller closes)."
  [agent-id store]
  (handlers/register-store! agent-id store)
  (try
    (handlers/handle-transcript-append! {:agent-id agent-id :turn 1 :role :assistant
                                         :content "done" :kanban-task-id card})
    (finally (handlers/deregister-store! agent-id))))

(defn- listed [dl-root jsonl-dir id]
  (first (filter #(= id (:id %))
                 (reaper/list-stores-on-disk {:datalevin-root dl-root :jsonl-dir jsonl-dir}))))

(deftest datalevin-store-is-marked-test
  (let [dl-root (str tmp-root "/dl-kind/dl")
        res     (tstore/make-store :datalevin {:agent-id "dl-ling" :project-id "hive" :root dl-root})]
    (if-not (r/ok? res)
      (is true "datalevin not on the classpath")
      (let [store (:ok res)]
        (append-carded! "dl-ling" store)
        (tstore/close! store)
        (is (= card (slurp (str dl-root "/hive/dl-ling/" marker/marker-name))))
        (let [d (listed dl-root (str tmp-root "/dl-kind/none") "dl-ling")]
          (is (true? (:card-linked? d)))
          (is (= :evidence (:kind (retention/classify-store d)))))))))

(deftest datahike-store-is-marked-test
  (let [jl-dir (str tmp-root "/dh-kind/jsonl")
        dir    (str jl-dir "/datahike/dh-ling")
        res    (tstore/make-store :datahike {:agent-id "dh-ling" :dir dir})]
    (if-not (r/ok? res)
      (is true "datahike not on the classpath")
      (let [store (:ok res)]
        (append-carded! "dh-ling" store)
        (testing "the marker does not disturb the store: it still reads"
          (is (= [card] (mapv :transcript/kanban-task-id
                              (:ok (tstore/query-by-agent store "dh-ling"))))))
        (tstore/close! store)
        (is (= card (slurp (str dir "/" marker/marker-name))))
        (let [d (listed (str tmp-root "/dh-kind/none") jl-dir "dh-ling")]
          (is (true? (:card-linked? d)))
          (is (= :evidence (:kind (retention/classify-store d)))))))))

(deftest jsonl-store-is-marked-test
  (let [jl-dir (str tmp-root "/jl-kind/jsonl")
        path   (str jl-dir "/jl-ling.jsonl")
        _      (.mkdirs (io/file jl-dir))
        store  (jsonl/->JsonlTranscriptStore "jl-ling" path)]
    (append-carded! "jl-ling" store)
    (is (= card (slurp (str path marker/file-marker-suffix))))
    (let [d (listed (str tmp-root "/jl-kind/none") jl-dir "jl-ling")]
      (is (true? (:card-linked? d)))
      (is (= :evidence (:kind (retention/classify-store d))))
      (testing "the marker is an artifact of the store, reaped with it"
        (is (some #(str/ends-with? % marker/file-marker-suffix) (:paths d)))))))

(defrecord NullIndex []
  tstore/ITranscriptStore
  (append-entry! [_ e] (r/ok e))
  (transcript-since [_ _] (r/ok []))
  (query-by-agent [_ _] (r/ok []))
  (query-by-time-range [_ _ _] (r/ok []))
  (fork-from-cursor [_ _] (r/err :transcript-store/unsupported {}))
  (close! [_] (r/ok {:closed? true})))

(deftest split-store-is-marked-through-its-structural-half-test
  (let [dl-root (str tmp-root "/split-kind/dl")
        res     (tstore/make-store :datalevin {:agent-id "split-ling" :project-id "hive" :root dl-root})]
    (if-not (r/ok? res)
      (is true "datalevin not on the classpath")
      (let [store (:ok (split/make-store {:structural (:ok res) :index (->NullIndex)}))]
        (append-carded! "split-ling" store)
        (tstore/close! store)
        (is (= card (slurp (str dl-root "/hive/split-ling/" marker/marker-name))))))))

(deftest an-entry-without-a-card-writes-no-marker-test
  (let [jl-dir (str tmp-root "/bare/jsonl")
        path   (str jl-dir "/bare-ling.jsonl")
        _      (.mkdirs (io/file jl-dir))
        store  (jsonl/->JsonlTranscriptStore "bare-ling" path)]
    (handlers/register-store! "bare-ling" store)
    (try
      (handlers/handle-transcript-append! {:agent-id "bare-ling" :turn 1 :role :user :content "x"})
      (finally (handlers/deregister-store! "bare-ling")))
    (is (not (.exists (io/file (str path marker/file-marker-suffix)))))))

(defn- captured-warns
  "Run `f` with timbre captured; returns the warn-level messages it logged."
  [f]
  (let [seen (atom [])]
    (log/with-merged-config
      {:min-level :trace
       :appenders {:println {:enabled? false}
                   :capture {:enabled? true :min-level :warn
                             :fn (fn [{:keys [level vargs]}]
                                   (when (= :warn level) (swap! seen conj vargs)))}}}
      (f))
    @seen))

(deftest a-failed-marker-write-is-logged-once-at-warn-test
  (marker/reset-warned!)
  (let [dir   (str tmp-root "/no-such-parent/" (System/nanoTime) "/store")
        store (jsonl/->JsonlTranscriptStore "unwritable" (str dir "/unwritable.jsonl"))
        warns (captured-warns
               (fn []
                 (is (nil? (marker/mark! store card)) "never throws")
                 (is (nil? (marker/mark! store card)))
                 (is (nil? (marker/mark! store card)))))]
    (is (= 1 (count warns)) "one warn for one location, not one per append")
    (is (str/includes? (str (first warns)) "card marker"))
    (is (str/includes? (str (first warns)) "unwritable.jsonl") "the warn names the location")
    (is (not (str/includes? (str (first warns)) card)) "the warn carries no card body"))
  (testing "a later successful write is silent"
    (let [jl-dir (str tmp-root "/ok-after/jsonl")
          _      (.mkdirs (io/file jl-dir))
          store  (jsonl/->JsonlTranscriptStore "fine" (str jl-dir "/fine.jsonl"))]
      (is (empty? (captured-warns #(marker/mark! store card)))))))

(deftest a-store-without-a-location-is-a-no-op-test
  (is (nil? (marker/store-location (->NullIndex))))
  (is (nil? (marker/mark! (->NullIndex) card))))
