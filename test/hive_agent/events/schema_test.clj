(ns hive-agent.events.schema-test
  "Drift tripwires for the event taxonomy.

   This subsystem needed no repair — the taxonomy was already data, builders
   already refuse an unregistered id, and every builder already emits a known
   one. What it lacked was anything that FAILS when those three drift apart.

   The sharp test is builders-and-taxonomy-agree: it calls every public builder
   and checks the id it emits is registered. A builder added without a taxonomy
   entry currently throws at its first call site in production; here it fails at
   build time instead."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.events.builders :as b]
            [hive-agent.events.schema :as es]
            [hive-agent.events.taxonomy :as taxonomy]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; The vocabularies are projections, not copies
;; =============================================================================

(deftest enums-are-derived-from-the-taxonomy
  (testing "EventId covers exactly the taxonomy's keys"
    (is (= (set (keys taxonomy/event-taxonomy)) (set (rest es/EventId))))
    (is (= (set (keys taxonomy/event-taxonomy)) es/event-ids)))

  (testing "BoundedContext covers exactly the declared contexts"
    (is (= (set (keys taxonomy/bounded-contexts)) (set (rest es/BoundedContext))))))

(deftest taxonomy-is-internally-consistent
  (testing "every event maps to a DECLARED bounded context"
    (let [declared (set (keys taxonomy/bounded-contexts))
          used     (set (vals taxonomy/event-taxonomy))]
      (is (empty? (set/difference used declared))
          (str "events map to undeclared contexts: "
               (set/difference used declared)))))

  (testing "every declared context actually carries events"
    ;; A context with no events is either dead vocabulary or a missing builder.
    (let [declared (set (keys taxonomy/bounded-contexts))
          used     (set (vals taxonomy/event-taxonomy))]
      (is (empty? (set/difference declared used))
          (str "contexts with no events: " (set/difference declared used))))))

;; =============================================================================
;; The tripwire — every builder emits a registered id
;; =============================================================================

(def ^:private builder-args
  "One representative argument map per builder. Builders take a single map and
   ignore keys they do not use, so a superset works for all of them."
  {:agent-id "a1" :turn 1 :role :assistant :cost-usd 0.0
   :project-id "hive" :vec-storage-id "v1" :content "c" :response {}
   :model "m" :attempt 1 :delay-ms 10 :category :rate-limited
   :status :working :error-message "e" :result {} :tool-calls []
   :tool-results [] :outcome {} :success? true :attempts 1
   :messages 1 :cache-blocks 1 :node-count 1 :peer-id "p1"
   :cost-usd-delta 0.0 :total-cost-usd 0.0 :constraint :max-turns
   :ling-id "l1" :task-id "t1" :run-id "r1" :from-model "a" :to-model "b"
   :spoof-reapplied? true :repaired? true :detail {} :orphan-count 0
   :turns 1 :tool-calls-made 0 :kg-path "/tmp" :variant :outcome/completed})

(def ^:private non-builders
  "Public fns of events.builders that build no event: the generic `event`
   constructor, and `result-evidence`, the pure reader of a loop result that
   the completion builders share."
  '#{event result-evidence})

(defn- public-builders
  "Every public fn in events.builders that builds an event (arity-1 map), minus
   the `non-builders`."
  []
  (->> (ns-publics 'hive-agent.events.builders)
       (remove (fn [[sym _]] (contains? non-builders sym)))
       (filter (fn [[_ v]] (fn? @v)))))

(deftest builders-and-taxonomy-agree
  (testing "every builder emits an id the taxonomy registers"
    (doseq [[sym v] (public-builders)]
      (let [[id payload] (try ((deref v) builder-args)
                              (catch Throwable t
                                [::threw (.getMessage t)]))]
        (if (= ::threw id)
          (is false (str sym " threw building an event: " payload))
          (do
            (is (contains? es/event-ids id)
                (str sym " emits " id ", which the taxonomy does not register"))
            (is (m/validate es/DomainEvent [id payload])
                (str sym " -> " (pr-str (m/explain es/DomainEvent [id payload]))))))))))

(deftest every-registered-event-is-reachable-from-a-builder
  (testing "no taxonomy entry is dead vocabulary"
    (let [emitted (into #{} (keep (fn [[_ v]]
                                    (try (first ((deref v) builder-args))
                                         (catch Throwable _ nil)))
                                  (public-builders)))]
      (is (empty? (set/difference es/event-ids emitted))
          (str "registered but no builder emits them: "
               (sort (set/difference es/event-ids emitted)))))))

;; =============================================================================
;; The guard
;; =============================================================================

(deftest unknown-event-is-refused-by-name
  (testing "an unregistered id throws, naming the offender"
    (let [e (is (thrown? clojure.lang.ExceptionInfo
                         (b/event :totally/made-up {})))]
      (is (= :totally/made-up (:event-id (ex-data e)))))))

(defspec every-registered-id-builds-a-valid-event 100
  (prop/for-all [id (gen/elements (vec es/event-ids))]
    (m/validate es/DomainEvent (b/event id {:agent-id "a"}))))

(deftest routing-keys-are-always-stamped
  (testing "payloads carry :event/id and :event/context for downstream filters"
    (doseq [id es/event-ids]
      (let [[_ payload] (b/event id {})]
        (is (= id (:event/id payload)))
        (is (= (get taxonomy/event-taxonomy id) (:event/context payload)))))))

(deftest registry-resolves-event-schemas
  (doseq [k (keys es/registered)]
    (is (some? (reg/schema k)) (str k " does not resolve"))))
