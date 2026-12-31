;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.transcript.mcp-tools-test
  "Unit suite for the `transcript` MCP tool dispatcher.

   Stubs the hive-mcp registry by `with-redefs`-ing the lookup helpers
   directly so tests run without hive-mcp on the classpath."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.transcript.store :as tstore]
            [hive-agent.transcript.mcp-tools :as tool]
            [hive-dsl.result :as r]
            [hive-agent.loop.transcript.handlers :as handlers]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.config :as config]))

(defn- read-edn [response]
  (try (edn/read-string (:text response))
       (catch Throwable _ nil)))

;; =============================================================================
;; Fake stores
;; =============================================================================

(defrecord StubFullStore [entries]
  tstore/ITranscriptStore
  (append-entry! [_ e] (r/ok e))
  (transcript-since [_ {:keys [turn]}]
    (r/ok (vec (filter #(> (long (:transcript/turn %)) (long turn)) entries))))
  (query-by-agent [_ _agent-id] (r/ok (vec entries)))
  (query-by-time-range [_ a b]
    (r/ok (vec (filter #(let [ts (:transcript/timestamp %)]
                          (and (<= a ts) (<= ts b))) entries))))
  (fork-from-cursor [s _] (r/ok s))
  (close! [_] (r/ok {:closed? true}))

  tstore/ITranscriptIndex
  (semantic-search [_ {:keys [query limit] :or {limit 20}}]
    (r/ok (vec (take limit
                     (map-indexed (fn [i e] (assoc e :score (- 1.0 (* 0.1 i))))
                                  entries))))))

(defrecord StubBareStore [entries]
  tstore/ITranscriptStore
  (append-entry! [_ e] (r/ok e))
  (transcript-since [_ _] (r/ok (vec entries)))
  (query-by-agent [_ _] (r/ok (vec entries)))
  (query-by-time-range [_ _ _] (r/ok (vec entries)))
  (fork-from-cursor [s _] (r/ok s))
  (close! [_] (r/ok {:closed? true})))

(defn- mk-entry
  ([turn] (mk-entry turn (str "q-" turn) :pending))
  ([turn qid status]
   {:transcript/agent-id           "a-1"
    :transcript/project-id         "proj-x"
    :transcript/turn               turn
    :transcript/role               :assistant
    :transcript/content            (str "content-" turn)
    :transcript/cost-usd           0.0
    :transcript/timestamp          (System/currentTimeMillis)
    :transcript/vec-storage-id     qid
    :transcript/embedding-status   status
    :transcript/embedding-attempts 0
    :transcript/tool-calls         []}))

(defn- with-store [store-by-agent f]
  (with-redefs [tool/resolve-store         (fn [aid] (get store-by-agent aid))
                tool/resolve-store-snapshot (fn [] (vec store-by-agent))]
    (f)))

(deftest resolve-store-is-independent-of-working-directory
  (let [agent-id (str "cwd-neutral-" (java.util.UUID/randomUUID))
        store (->StubFullStore [])
        original-dir (System/getProperty "user.dir")
        cwd-a (str original-dir "/one-project-path")
        cwd-b (str original-dir "/another-project-path")]
    (try
      (handlers/register-store! agent-id store)
      (let [resolved-a (do (System/setProperty "user.dir" cwd-a)
                           (#'tool/resolve-store agent-id))
            resolved-b (do (System/setProperty "user.dir" cwd-b)
                           (#'tool/resolve-store agent-id))]
        (is (identical? store resolved-a) "the first cwd resolves the registered store")
        (is (identical? resolved-a resolved-b)
            "changing cwd must not select a different transcript store"))
      (finally
        (System/setProperty "user.dir" original-dir)
        (handlers/deregister-store! agent-id)))))

;; =============================================================================
;; Dispatch / unknown command
;; =============================================================================

(deftest unknown-command-returns-isError
  (let [r (tool/handle-transcript {:command "wat"})]
    (is (true? (:isError r)))
    (let [parsed (read-edn r)]
      (is (= :transcript/unknown-command (:error parsed)))
      (is (= ["get" "ingest" "list" "run" "runs" "search" "stats"]
             (-> parsed :details :available))))))

(deftest dispatch-catches-thrown-handlers
  (with-redefs [tool/handle-list (fn [_] (throw (ex-info "boom" {})))]
    (let [r (tool/handle-transcript {:command "list" :agent_id "a-1"})]
      (is (true? (:isError r)))
      (is (= :transcript/exception (:error (read-edn r)))))))

;; =============================================================================
;; get
;; =============================================================================

(deftest get-requires-agent-and-vec-storage-id
  (is (true? (:isError (tool/handle-transcript {:command "get"}))))
  (is (= :transcript/missing-agent-id
         (:error (read-edn (tool/handle-transcript {:command "get"})))))
  (is (= :transcript/missing-vec-storage-id
         (:error (read-edn (tool/handle-transcript {:command "get" :agent_id "a-1"}))))))

(deftest get-no-store
  (with-store {}
    #(let [r (tool/handle-transcript {:command "get"
                                       :agent_id "a-1"
                                       :vec_storage_id "q-1"})]
       (is (true? (:isError r)))
       (is (= :transcript/no-store (:error (read-edn r)))))))

(deftest get-found
  (let [store (->StubFullStore [(mk-entry 1 "q-1" :ready)
                                (mk-entry 2 "q-2" :pending)])]
    (with-store {"a-1" store}
      #(let [r (tool/handle-transcript {:command "get"
                                         :agent_id "a-1"
                                         :vec_storage_id "q-2"})]
         (is (nil? (:isError r)))
         (let [parsed (read-edn r)]
           (is (= :ok (:status parsed)))
           (is (= "q-2" (-> parsed :entry :vec-storage-id)))
           (is (= "pending" (-> parsed :entry :embedding-status))))))))

(deftest get-not-found
  (let [store (->StubFullStore [(mk-entry 1 "q-1" :ready)])]
    (with-store {"a-1" store}
      #(let [r (tool/handle-transcript {:command "get"
                                         :agent_id "a-1"
                                         :vec_storage_id "q-missing"})]
         (is (true? (:isError r)))
         (is (= :transcript/not-found (:error (read-edn r))))))))

;; =============================================================================
;; list
;; =============================================================================

(deftest list-requires-agent-id
  (is (= :transcript/missing-agent-id
         (:error (read-edn (tool/handle-transcript {:command "list"}))))))

(deftest list-returns-entries
  (let [store (->StubFullStore [(mk-entry 1) (mk-entry 2) (mk-entry 3)])]
    (with-store {"a-1" store}
      #(let [parsed (read-edn (tool/handle-transcript
                                {:command "list" :agent_id "a-1"}))]
         (is (= :ok    (:status parsed)))
         (is (= 3      (:total parsed)))
         (is (= 3      (:count parsed)))
         (is (= [1 2 3] (mapv :turn (:entries parsed))))))))

(deftest list-shows-the-card-of-an-entry-that-has-one
  (let [carded (assoc (mk-entry 1) :transcript/kanban-task-id "20261206162704-44594b7b")
        store  (->StubFullStore [carded (mk-entry 2)])]
    (with-store {"a-1" store}
      #(let [[e1 e2] (:entries (read-edn (tool/handle-transcript
                                           {:command "list" :agent_id "a-1"})))]
         (is (= "20261206162704-44594b7b" (:kanban-task-id e1)))
         (is (not (contains? e2 :kanban-task-id))
             "an entry without a card shows no key, as before")))))

(deftest list-respects-limit
  (let [store (->StubFullStore [(mk-entry 1) (mk-entry 2) (mk-entry 3) (mk-entry 4)])]
    (with-store {"a-1" store}
      #(let [parsed (read-edn (tool/handle-transcript
                                {:command "list" :agent_id "a-1" :limit 2}))]
         (is (= 2 (:count parsed)))
         (is (= 4 (:total parsed)))))))

;; =============================================================================
;; search
;; =============================================================================

(deftest search-requires-query-and-agent
  (is (= :transcript/missing-query
         (:error (read-edn (tool/handle-transcript {:command "search" :agent_id "a-1"})))))
  (is (= :transcript/missing-agent-id
         (:error (read-edn (tool/handle-transcript {:command "search" :query "hi"}))))))

(deftest search-rejects-non-index-store
  (let [bare (->StubBareStore [(mk-entry 1)])]
    (with-store {"a-1" bare}
      #(let [r (tool/handle-transcript {:command "search"
                                         :agent_id "a-1"
                                         :query "hi"})]
         (is (true? (:isError r)))
         (is (= :transcript/index-unavailable (:error (read-edn r))))))))

(deftest search-happy-path
  (let [store (->StubFullStore [(mk-entry 1) (mk-entry 2)])]
    (with-store {"a-1" store}
      #(let [parsed (read-edn (tool/handle-transcript
                                {:command "search"
                                 :agent_id "a-1"
                                 :query   "hello"
                                 :limit   2}))]
         (is (= :ok (:status parsed)))
         (is (= 2 (:count parsed)))
         (is (every? :score (:hits parsed)))))))

;; =============================================================================
;; stats
;; =============================================================================

(deftest stats-with-no-agent-returns-all
  (let [a (->StubFullStore [(mk-entry 1 "q-1" :ready)
                            (mk-entry 2 "q-2" :pending)
                            (mk-entry 3 "q-3" :failed)])]
    (with-store {"a-1" a}
      #(let [parsed (read-edn (tool/handle-transcript {:command "stats"}))]
         (is (= :ok (:status parsed)))
         (is (= 1 (count (:agents parsed))))
         (let [first-agent (first (:agents parsed))]
           (is (= "a-1" (:agent-id first-agent)))
           (is (= 3 (:total first-agent)))
           (is (= 1 (:pending first-agent)))
           (is (= 1 (:ready first-agent)))
           (is (= 1 (:failed first-agent))))))))

(deftest stats-per-agent
  (let [store (->StubFullStore [(mk-entry 1 "q-1" :pending)
                                (mk-entry 2 "q-2" :pending)])]
    (with-store {"a-1" store}
      #(let [parsed (read-edn (tool/handle-transcript
                                {:command "stats" :agent_id "a-1"}))
             agent (:agent parsed)]
         (is (= "a-1" (:agent-id agent)))
         (is (= 2 (:total agent)))
         (is (= 2 (:pending agent)))
         ;; StubFullStore lacks :structural/:index slots → not a split store
         (is (false? (:split? agent)))))))

(deftest stats-no-store
  (with-store {}
    #(let [r (tool/handle-transcript {:command "stats" :agent_id "a-1"})]
       (is (true? (:isError r)))
       (is (= :transcript/no-store (:error (read-edn r)))))))

(deftest run-clips-content-by-default-and-honours-full-and-max-chars
  (let [s    (cp/memory-store)
        big  (apply str (repeat 1000 "x"))
        _    (cp/put-run! s {:run/id "r1" :run/task "t"})
        _    (cp/append-messages! s "r1" (cp/stamp 0 1 [{:role "user" :content big}
                                                         {:role "assistant" :content "short"}]))
        run  (fn [m]
               (with-redefs [config/resolve-chat-point-store (constantly s)]
                 (read-edn (tool/handle-transcript (merge {:command "run" :run_id "r1"} m)))))
        lens (fn [r] (mapv (comp count :content) (:messages r)))]
    (testing "default keeps the 400-char preview"
      (is (= [400 5] (lens (run {})))))
    (testing "full returns the whole content"
      (is (= [1000 5] (lens (run {:full true})))))
    (testing "max_chars sets another cap"
      (is (= [50 5] (lens (run {:max_chars 50}))))
      (is (= [1000 5] (lens (run {:max_chars 5000}))))
      (is (= [50 5] (lens (run {:max_chars "50"})))))
    (testing "full wins over max_chars; a bad max_chars falls back to the preview"
      (is (= [1000 5] (lens (run {:full true :max_chars 50}))))
      (is (= [400 5] (lens (run {:max_chars 0}))))
      (is (= [400 5] (lens (run {:max_chars "abc"})))))))
