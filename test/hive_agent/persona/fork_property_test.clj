(ns hive-agent.persona.fork-property-test
  "Property-based tests for hive-agent.persona.fork.

   Properties (200 runs each):
     1. fork-is-total: fork never throws for any Parent x Config x child-id.
     2. fork-tx-data-is-datahike-shape: for every ok result, every tx
        element is a map with :entry/id (string), :entry/type, and a
        timestamp attribute.
     3. fork-round-trip: the child persona in the ok result equals the
        one `persona/spawn` would produce from the same inputs."
  (:require [clojure.test                    :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators   :as gen]
            [clojure.test.check.properties   :as prop]
            [hive-agent.persona              :as p]
            [hive-agent.persona.fork         :as fork]
            [hive-agent.state                :as s]
            [hive-dsl.result                 :as r])
  (:import  [java.util Date]))

;; =============================================================================
;; Generators (mirror persona-property-test but local to this ns)
;; =============================================================================

(def gen-id
  (gen/elements [:p/a :p/b :p/c :p/d :p/root "str-id"]))

(def gen-strategy
  (gen/elements [:default :tooled :headless]))

(def gen-budget
  (gen/fmap (fn [t] {:turns t})
            (gen/fmap #(Math/abs ^long %) gen/small-integer)))

(def gen-agent-state-non-terminal
  (gen/one-of
   [(gen/return (s/agent-state :idle))
    (gen/fmap (fn [p] (s/agent-state :spawning {:parent p})) gen-id)
    (gen/fmap (fn [[t k]] (s/agent-state :executing {:turn t :strategy k}))
              (gen/tuple (gen/fmap #(Math/abs ^long %) gen/small-integer)
                         gen-strategy))]))

(def gen-agent-state-terminal
  (gen/one-of
   [(gen/return (s/agent-state :done {:exit-code :completed :result nil}))
    (gen/return (s/agent-state :error {:err {:why :boom}}))]))

(def gen-any-state
  (gen/one-of
   [(gen/map (gen/elements [:a :b :c]) gen/small-integer)
    gen/small-integer
    (gen/return nil)
    gen-agent-state-non-terminal
    gen-agent-state-terminal]))

(def gen-non-terminal-state
  (gen/one-of
   [(gen/map (gen/elements [:a :b :c]) gen/small-integer)
    gen/small-integer
    (gen/return nil)
    gen-agent-state-non-terminal]))

(def gen-parent
  "Generator over any Persona (root or child), with any :state (including
   terminal) — fork must tolerate terminal without throwing."
  (gen/one-of
   [(gen/fmap (fn [[id st]]
                (p/persona :persona/root {:id id :parent nil :state st}))
              (gen/tuple gen-id gen-any-state))
    (gen/fmap (fn [[id par st bud]]
                (p/persona :persona/child
                           {:id id :parent par :state st :budget bud}))
              (gen/tuple gen-id gen-id gen-any-state gen-budget))]))

(def gen-parent-non-terminal
  "Parent whose :state is guaranteed non-terminal — for round-trip tests
   where we want to exercise the ok path."
  (gen/one-of
   [(gen/fmap (fn [[id st]]
                (p/persona :persona/root {:id id :parent nil :state st}))
              (gen/tuple gen-id gen-non-terminal-state))
    (gen/fmap (fn [[id par st bud]]
                (p/persona :persona/child
                           {:id id :parent par :state st :budget bud}))
              (gen/tuple gen-id gen-id gen-non-terminal-state gen-budget))]))

(def gen-config
  (gen/fmap (fn [[b k]]
              (p/persona-config :config/default
                                {:budget b :strategy k}))
            (gen/tuple gen-budget gen-strategy)))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- result? [x]
  (or (r/ok? x) (r/err? x)))

;; =============================================================================
;; Property 1 — fork is total (never throws)
;; =============================================================================

(defspec fork-is-total 200
  (prop/for-all [parent gen-parent
                 cfg    gen-config
                 cid    gen-id]
    (let [res (try (fork/fork parent cfg cid) (catch Throwable t t))]
      (result? res))))

;; =============================================================================
;; Property 2 — tx-data in ok results is Datahike-shape
;; =============================================================================

(defspec fork-tx-data-is-datahike-shape 200
  (prop/for-all [parent gen-parent
                 cfg    gen-config
                 cid    gen-id]
    (let [res (try (fork/fork parent cfg cid) (catch Throwable t t))]
      (and (result? res)
           (if (r/ok? res)
             (let [{:keys [tx-data]} (:ok res)]
               (and (vector? tx-data)
                    (pos? (count tx-data))
                    (every? map? tx-data)
                    (every? #(string? (:entry/id %)) tx-data)
                    (every? #(keyword? (:entry/type %)) tx-data)
                    (every? #(instance? Date (:entry/created-at %))
                            tx-data)))
             true)))))

;; =============================================================================
;; Property 3 — fork's :child matches persona/spawn's :ok
;; =============================================================================

(defspec fork-round-trip 200
  (prop/for-all [parent gen-parent-non-terminal
                 cfg    gen-config
                 cid    gen-id]
    (let [spawned (p/spawn parent cfg cid)
          forked  (fork/fork parent cfg cid)]
      (if (r/ok? spawned)
        (and (r/ok? forked)
             (= (:ok spawned) (:child (:ok forked))))
        ;; If spawn errs, fork must err with the same :error category.
        (and (r/err? forked)
             (= (:error spawned) (:error forked)))))))

;; =============================================================================
;; Sanity — generators produce valid values
;; =============================================================================

(deftest generators-produce-valid-values
  (is (every? p/persona?        (map (fn [seed] (gen/generate gen-parent 30 seed)) (range 20))))
  (is (every? p/persona?        (map (fn [seed] (gen/generate gen-parent-non-terminal 30 seed)) (range 20))))
  (is (every? p/persona-config? (map (fn [seed] (gen/generate gen-config 30 seed)) (range 20)))))
