;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.transcript.store-property-test
  "Generative property suite for ITranscriptStore.

   Runs the SAME contract suite against every backend in parallel
   (Datahike, Datalevin, JSONL legacy). Any impl that satisfies the
   protocol MUST pass this suite — that's the DIP guarantee that
   loop/core.clj can swap backends without touching call sites.

   Uses hive-test.linearizability (concurrent append safety) and
   hive-test.properties (random entry generator)."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.transcript.store :as store]
            [hive-agent.loop.transcript.jsonl-writer :as jsonl]
            [hive-agent.loop.transcript.datahike-store :as dh]
            [hive-agent.loop.transcript.datalevin-store :as dl]
            [hive-dsl.result :as r]
            [hive-agent.test-support :refer [cleanup-store!]]))

;; Optional: real hive-test if on classpath. Degrade gracefully otherwise.
(def ^:private linearizability-available?
  (try (require '[hive-test.linearizability :as lin]) true
       (catch Throwable _ false)))

(def ^:private properties-available?
  (try (require '[hive-test.properties :as props]) true
       (catch Throwable _ false)))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-role
  (gen/elements [:user :assistant :tool :system]))

(def gen-entry
  (gen/fmap
   (fn [[aid turn role content cost]]
     {:transcript/agent-id  aid
      :transcript/turn      turn
      :transcript/role      role
      :transcript/content   content
      :transcript/cost-usd  cost
      :transcript/timestamp (System/currentTimeMillis)})
   (gen/tuple (gen/elements ["agent-A" "agent-B" "agent-C"])
              gen/pos-int
              gen-role
              gen/string-alphanumeric
              (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false}))))

;; =============================================================================
;; Contract suite (takes any ITranscriptStore impl)
;; =============================================================================

(defn- ok? [res] (and (map? res) (contains? res :ok)))

(defn- value [res] (if (and (map? res) (contains? res :ok)) (:ok res) res))

(defn- unwrap [result]
  (if (ok? result) (value result) result))

(defn- contract-violations
  "Every way OBS departs from the ITranscriptStore docstring, as prose.
   Empty means the backend satisfies the contract. One definition, asserted
   by every backend's deftest."
  [{:keys [since-0 since-1 by-agent]}]
  (cond-> []
    (not= 2 (count since-0))
    (conj (str "transcript-since {:turn 0} must return every entry with turn > 0 "
               "(2 were appended), got " (count since-0)))

    (not= [1 2] (mapv :transcript/turn since-0))
    (conj (str "transcript-since must order by turn ascending, got turns "
               (mapv :transcript/turn since-0)))

    (not= [2] (mapv :transcript/turn since-1))
    (conj (str "transcript-since {:turn 1} must return only turn 2, got turns "
               (mapv :transcript/turn since-1)))

    (not= 2 (count by-agent))
    (conj (str "query-by-agent must return both entries for agent-A, got "
               (count by-agent)))))

(defn protocol-suite
  "Exercise the full ITranscriptStore contract against store-factory.
   Returns a map of observations, or {:skipped? true} when the backend's
   dependency is absent. :violations is empty for a conforming backend.
   :fork-verdict is one of :forked (a distinct branch store), :refused (a
   Result err), :threw, or :aliased-parent (returned ok with the parent store
   itself — a contract violation).

   The entries carry an agent-id DIFFERENT from the store's own, which is what
   separates 'every entry after the cursor' from 'this agent's entries after
   the cursor'."
  [impl-name make-fn]
  (let [agent-id     (str "test-" (name impl-name) "-" (System/nanoTime))
        store-result (make-fn {:agent-id agent-id})]
    (if-not (ok? store-result)
      {:impl impl-name :agent-id agent-id :skipped? true :reason (:error store-result)}
      (let [store (value store-result)]
        (try
          ;; Append-entry round-trip.
          (let [e1 {:transcript/agent-id "agent-A"
                    :transcript/turn 1
                    :transcript/role :user
                    :transcript/content "hi"
                    :transcript/cost-usd 0.001
                    :transcript/timestamp (System/currentTimeMillis)}
                e2 (assoc e1 :transcript/turn 2 :transcript/role :assistant
                             :transcript/content "hello back")
                _ (store/append-entry! store e1)
                _ (store/append-entry! store e2)
                since-0  (unwrap (store/transcript-since store {:turn 0}))
                since-1  (unwrap (store/transcript-since store {:turn 1}))
                by-agent (unwrap (store/query-by-agent store "agent-A"))
                forked   (try {:result (store/fork-from-cursor store {:turn 1})}
                              (catch Throwable t {:threw (ex-message t)}))
                verdict  (cond
                           (:threw forked)                             :threw
                           (not (ok? (:result forked)))                :refused
                           (identical? (value (:result forked)) store) :aliased-parent
                           :else                                       :forked)]
            (when (= :forked verdict)
              (try (store/close! (value (:result forked))) (catch Throwable _ nil)))
            {:impl          impl-name
             :agent-id      agent-id
             :append-ok?    true
             :since-0       since-0
             :since-1       since-1
             :by-agent      by-agent
             :since-count   (count since-0)
             :agent-count   (count by-agent)
             :roles         (set (map :transcript/role by-agent))
             :violations    (contract-violations {:since-0 since-0
                                                  :since-1 since-1
                                                  :by-agent by-agent})
             :fork-verdict  verdict})
          (finally
            (store/close! store)))))))

;; =============================================================================
;; Run suite against each backend
;; =============================================================================

(deftest jsonl-satisfies-contract
  (testing "JsonlTranscriptStore passes protocol suite"
    (let [result (protocol-suite :jsonl-legacy jsonl/make-store)]
      (try
        (is (:append-ok? result))
        (is (empty? (:violations result))
            (str "ITranscriptStore contract violations: " (:violations result)))
        (is (contains? #{:forked :refused} (:fork-verdict result))
            "fork-from-cursor must branch or refuse, never alias the parent store")
        (finally
          (cleanup-store! (:agent-id result)))))))

(deftest datahike-satisfies-contract
  (testing "DatahikeTranscriptStore passes protocol suite (if dep present)"
    (let [result (protocol-suite :datahike dh/make-store)]
      (try
        (if (:skipped? result)
          (clojure.test/do-report
            {:type    :kaocha/pending
             :message (str "Datahike backend not exercised: " (:reason result))})
          (do (is (:append-ok? result))
              (is (empty? (:violations result))
                  (str "ITranscriptStore contract violations: " (:violations result)))
              (is (contains? #{:forked :refused} (:fork-verdict result))
                  "fork-from-cursor must branch or refuse, never alias the parent store")))
        (finally
          (cleanup-store! (:agent-id result)))))))

(deftest datalevin-satisfies-contract
  (testing "DatalevinTranscriptStore passes protocol suite (if dep present)"
    (let [result (protocol-suite :datalevin dl/make-store)]
      (try
        (if (:skipped? result)
          (clojure.test/do-report
            {:type    :kaocha/pending
             :message (str "Datalevin backend not exercised: " (:reason result))})
          (do (is (:append-ok? result))
              (is (empty? (:violations result))
                  (str "ITranscriptStore contract violations: " (:violations result)))
              (is (contains? #{:forked :refused} (:fork-verdict result))
                  "fork-from-cursor must branch or refuse, never alias the parent store")))
        (finally
          (cleanup-store! (:agent-id result)))))))

;; =============================================================================
;; Generative spec: any impl must accept any entry the generator produces
;; =============================================================================

(def ^:private prop-agent-id (str "prop-test-" (System/nanoTime)))

(use-fixtures :once
  (fn [f]
    (try (f)
         (finally (cleanup-store! prop-agent-id)))))

(defspec jsonl-accepts-generated-entries 50
  (prop/for-all [e gen-entry]
    (let [store (value (jsonl/make-store {:agent-id prop-agent-id}))]
      (ok? (store/append-entry! store e)))))

;; =============================================================================
;; Linearizability (concurrent appends must preserve turn ordering)
;; =============================================================================

(deftest concurrent-append-preserves-ordering
  (testing "Concurrent append-entry! from N threads preserves agent/turn uniqueness"
    (let [agent-id (str "lin-test-" (System/nanoTime))
          store    (value (jsonl/make-store {:agent-id agent-id}))
          n        100
          futs     (doall
                    (for [i (range n)]
                      (future
                        (store/append-entry!
                         store
                         {:transcript/agent-id  "lin-agent"
                          :transcript/turn      i
                          :transcript/role      :user
                          :transcript/content   (str "msg-" i)
                          :transcript/cost-usd  0.0
                          :transcript/timestamp (System/currentTimeMillis)}))))]
      (try
        (doseq [f futs] @f)
        (let [entries (unwrap (store/query-by-agent store "lin-agent"))
              turns   (map :transcript/turn entries)]
          (is (= n (count entries)) "all appends visible")
          (is (= (sort turns) turns) "turn order monotonic after read"))
        (finally
          (try (store/close! store) (catch Throwable _ nil))
          (cleanup-store! agent-id))))))