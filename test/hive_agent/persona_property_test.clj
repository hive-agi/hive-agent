(ns hive-agent.persona-property-test
  "Property-based tests for hive-agent.persona.

   Properties:
     1. spawn is total: for any Persona parent x PersonaConfig cfg x any
        child-id, spawn returns a Result (ok or err) and never throws.
     2. merge-back is total: for any (parent, child, result) the fn returns
        a Result and never throws.
     3. Round trip: when parent has a map :state and the merge payload is a
        map, the keys of the payload appear in the resulting parent :state
        after spawn + merge-back."
  (:require [clojure.test                    :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators   :as gen]
            [clojure.test.check.properties   :as prop]
            [hive-agent.persona              :as p]
            [hive-agent.state                :as s]
            [hive-dsl.result                 :as r]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-id
  (gen/elements [:p/a :p/b :p/c :p/d :p/root]))

(def gen-strategy
  (gen/elements [:default :tooled :headless]))

(def gen-budget
  (gen/fmap (fn [t] {:turns t})
            (gen/fmap #(Math/abs ^long %) gen/small-integer)))

(def gen-agent-state-non-terminal
  "Generator over non-terminal AgentState variants (to keep spawn happy
   path dominant and round-trip tractable)."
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
  "Mix: map states, scalars, and AgentStates (incl. terminal)."
  (gen/one-of
   [(gen/map (gen/elements [:a :b :c]) gen/small-integer)
    gen/small-integer
    (gen/return nil)
    gen-agent-state-non-terminal
    gen-agent-state-terminal]))

(def gen-map-state
  (gen/map (gen/elements [:a :b :c :d]) gen/small-integer))

(def gen-parent
  "Generator over any Persona (root or child)."
  (gen/one-of
   [(gen/fmap (fn [[id st]]
                (p/persona :persona/root {:id id :parent nil :state st}))
              (gen/tuple gen-id gen-any-state))
    (gen/fmap (fn [[id par st bud]]
                (p/persona :persona/child
                           {:id id :parent par :state st :budget bud}))
              (gen/tuple gen-id gen-id gen-any-state gen-budget))]))

(def gen-parent-map-state
  "Parent with a map :state and non-terminal AgentState-free content."
  (gen/fmap (fn [[id st]]
              (p/persona :persona/root {:id id :parent nil :state st}))
            (gen/tuple gen-id gen-map-state)))

(def gen-config
  (gen/fmap (fn [[b k]]
              (p/persona-config :config/default
                                {:budget b :strategy k}))
            (gen/tuple gen-budget gen-strategy)))

(def gen-payload-any
  gen/any-printable)

(def gen-payload-map
  (gen/map (gen/elements [:x :y :z :w]) gen/small-integer))

(def gen-merge-result
  (gen/one-of
   [(gen/fmap (fn [pl] (p/merge-result :merge/ok {:payload pl}))
              gen-payload-any)
    (gen/fmap (fn [[rsn dt]] (p/merge-result :merge/err
                                             {:reason rsn :detail dt}))
              (gen/tuple (gen/elements [:boom :budget :timeout])
                         (gen/map (gen/elements [:a :b]) gen/small-integer)))]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- result? [x]
  (or (r/ok? x) (r/err? x)))

;; =============================================================================
;; Property 1 — spawn is total
;; =============================================================================

(defspec spawn-is-total 200
  (prop/for-all [parent gen-parent
                 cfg    gen-config
                 cid    gen-id]
    (let [res (try (p/spawn parent cfg cid) (catch Throwable t t))]
      (result? res))))

;; =============================================================================
;; Property 2 — merge-back is total
;; =============================================================================

(defspec merge-back-is-total 200
  (prop/for-all [parent gen-parent
                 child  gen-parent
                 mr     gen-merge-result]
    (let [res (try (p/merge-back parent child mr) (catch Throwable t t))]
      (result? res))))

;; =============================================================================
;; Property 3 — round trip: :merge/ok with map payload preserves keys
;; =============================================================================

(defspec merge-ok-preserves-payload-keys 200
  (prop/for-all [parent  gen-parent-map-state
                 cfg     gen-config
                 cid     gen-id
                 payload gen-payload-map]
    (let [spawn-res (p/spawn parent cfg cid)]
      (and
       (r/ok? spawn-res)
       (let [child (:ok spawn-res)
             mr    (p/merge-result :merge/ok {:payload payload})
             mres  (p/merge-back parent child mr)]
         (and (r/ok? mres)
              (let [parent-state (:state (:ok mres))]
                (and (map? parent-state)
                     (every? #(contains? parent-state %)
                             (keys payload))))))))))

;; =============================================================================
;; Sanity — generators produce valid values
;; =============================================================================

(deftest generators-produce-valid-values
  (is (every? p/persona?        (map (fn [seed] (gen/generate gen-parent 30 seed)) (range 20))))
  (is (every? p/persona-config? (map (fn [seed] (gen/generate gen-config 30 seed)) (range 20))))
  (is (every? p/merge-result?   (map (fn [seed] (gen/generate gen-merge-result 30 seed)) (range 20)))))
