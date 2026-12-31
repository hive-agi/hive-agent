;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.transcript.integration-test
  "End-to-end integration: real DatalevinTranscriptStore + stub
   ITranscriptIndex + SplitTranscriptStore + hive-mcp registry +
   transcript MCP tool + sweeper. Validates the full split-store
   write/read/sweep loop without standing up a real qdrant."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.transcript.datalevin-store :as dl]
            [hive-agent.loop.transcript.split-store :as split]
            [hive-agent.loop.transcript.store :as ts]
            [hive-agent.loop.transcript.sweeper :as sw]
            [hive-agent.transcript.mcp-tools :as tool]
            [hive-dsl.result :as r]
            [hive-agent.loop.transcript.handlers :as reg]))

(defrecord StubIndex []
  ts/ITranscriptStore
  (append-entry! [_ e] (r/ok e))
  (transcript-since [_ _] (r/ok []))
  (query-by-agent [_ _] (r/ok []))
  (query-by-time-range [_ _ _] (r/ok []))
  (fork-from-cursor [s _] (r/ok s))
  (close! [_] (r/ok {:closed? true}))
  ts/ITranscriptIndex
  (semantic-search [_ {:keys [query]}]
    (r/ok [{:transcript/agent-id        "e2e"
            :transcript/turn            1
            :transcript/vec-storage-id  "stub"
            :transcript/role            :assistant
            :transcript/content         (str "hit-" query)
            :score                      0.99}])))

(defn- delete-recursively [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-recursively c)))
  (.delete f))

(def ^:private state (atom {}))

(defn- with-clean-store [t]
  (let [agent-id "e2e-int"
        tmp-dir  (str "/tmp/hive-e2e-int-" (System/currentTimeMillis))
        dl-r     (dl/make-store {:agent-id agent-id :dir tmp-dir})
        index    (->StubIndex)
        sp-r     (when (r/ok? dl-r)
                   (split/make-store {:structural (:ok dl-r) :index index}))]
    (when (r/ok? sp-r)
      (reset! state {:agent-id agent-id
                     :tmp-dir  tmp-dir
                     :split    (:ok sp-r)
                     :datalevin (:ok dl-r)})
      (reg/register-store! agent-id (:ok sp-r)))
    (try
      (t)
      (finally
        (try (reg/deregister-store! agent-id) (catch Throwable _ nil))
        (try (ts/close! (:split @state)) (catch Throwable _ nil))
        (delete-recursively (io/file tmp-dir))))))

(use-fixtures :each with-clean-store)

(defn- read-edn [response]
  (try (edn/read-string (:text response))
       (catch Throwable _ nil)))

(deftest split-store-append-annotates-watermark
  (testing "append-entry! through SplitTranscriptStore stamps :pending + :vec-storage-id"
    (let [{:keys [split agent-id]} @state
          _ (ts/append-entry! split
                              (ts/normalize-entry {:role "assistant" :content "hi"}
                                                  {:agent-id agent-id :turn 1}))
          r (ts/query-by-agent split agent-id)
          entries (when (r/ok? r) (:ok r))
          first-e (first entries)]
      (is (= 1 (count entries)))
      (is (= :pending (:transcript/embedding-status first-e)))
      (is (string? (:transcript/vec-storage-id first-e)))
      (is (= 0 (:transcript/embedding-attempts first-e))))))

(deftest mcp-tool-stats-and-list
  (testing "handle-stats + handle-list via the MCP boundary"
    (let [{:keys [split agent-id]} @state]
      (dotimes [i 3]
        (ts/append-entry! split
                          (ts/normalize-entry {:role "assistant" :content (str "turn-" i)}
                                              {:agent-id agent-id :turn (inc i)})))
      (let [stats (read-edn (tool/handle-transcript
                              {:command "stats" :agent_id agent-id}))]
        (is (= :ok (:status stats)))
        (is (= 3 (-> stats :agent :total)))
        (is (= 3 (-> stats :agent :pending)))
        (is (true? (-> stats :agent :split?))))
      (let [lst (read-edn (tool/handle-transcript
                            {:command "list" :agent_id agent-id}))]
        (is (= 3 (:count lst)))
        (is (= [1 2 3] (mapv :turn (:entries lst))))
        (is (every? string? (mapv :vec-storage-id (:entries lst))))
        (is (every? #(= "pending" %) (mapv :embedding-status (:entries lst))))))))

(deftest mcp-tool-get-by-vec-storage-id
  (testing "handle-get fetches the entry by its watermark id"
    (let [{:keys [split agent-id]} @state]
      (ts/append-entry! split
                        (ts/normalize-entry {:role "assistant" :content "needle"}
                                            {:agent-id agent-id :turn 42}))
      (let [list-r (read-edn (tool/handle-transcript
                                {:command "list" :agent_id agent-id}))
            vid    (-> list-r :entries first :vec-storage-id)
            r      (read-edn (tool/handle-transcript
                                {:command "get"
                                 :agent_id agent-id
                                 :vec_storage_id vid}))]
        (is (= :ok (:status r)))
        (is (= vid (-> r :entry :vec-storage-id)))
        (is (= 42 (-> r :entry :turn)))
        (is (= "needle" (-> r :entry :content)))))))

(deftest mcp-tool-search-via-stub-index
  (testing "handle-search delegates to the index half"
    (let [{:keys [agent-id]} @state
          r (read-edn (tool/handle-transcript
                        {:command "search"
                         :agent_id agent-id
                         :query    "anything"
                         :limit    5}))]
      (is (= :ok (:status r)))
      (is (= 1 (:count r)))
      (is (string? (-> r :hits first :content)))
      (is (number? (-> r :hits first :score))))))

(deftest sweeper-redispatches-pending
  (testing "sweep-once! finds :pending rows and emits :transcript/embed-pending"
    (let [{:keys [agent-id split]} @state
          dispatched (atom [])
          ;; Pre-load 2 turns
          _ (ts/append-entry! split
                              (ts/normalize-entry {:role "assistant" :content "a"}
                                                  {:agent-id agent-id :turn 1}))
          _ (ts/append-entry! split
                              (ts/normalize-entry {:role "user" :content "b"}
                                                  {:agent-id agent-id :turn 2}))
          summary (sw/sweep-once! {:older-than-ms 0
                                   :max-attempts  5
                                   :dispatch-fn   #(swap! dispatched conj %)})]
      (is (= 1 (:stores summary)))
      (is (= 2 (:scanned summary)))
      (is (= 2 (:re-emitted summary)))
      (is (zero? (:skipped summary)))
      (is (= 2 (count @dispatched)))
      (is (every? #(= :transcript/embed-pending (first %)) @dispatched))
      (is (every? #(string? (:vec-storage-id (second %))) @dispatched))
      (is (every? #(= agent-id (:agent-id (second %))) @dispatched)))))
