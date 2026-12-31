(ns hive-agent.loop.grant-property-test
  "Laws of hive-agent.loop.grant: the subset law, attenuate idempotent and
   monotone, unrestricted the identity, widening always denied. Mutation
   witnesses prove the laws have teeth."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-dsl.result :as r]
            [hive-test.mutation :refer [deftest-mutations]]
            [hive-agent.loop.grant :as g]))

;; =============================================================================
;; Generators
;; =============================================================================

(def ^:private gen-tool
  (gen/elements ["memory" "kanban" "agent" "memory:add" "memory:search"
                 "kanban:list" "agent:spawn" "hivemind:ask"]))

(def ^:private gen-name (gen/elements ["hive" "hive-mcp" "global" "a" "b" "c" "d"]))

(defn- gen-set [elem]
  (gen/one-of [(gen/return :all) (gen/fmap set (gen/vector elem 0 4))]))

(def ^:private gen-bound
  (gen/one-of [(gen/return :unbounded) (gen/choose 0 6)]))

(def ^:private gen-dimension-value
  {:tools        (gen-set gen-tool)
   :memory-read  (gen-set gen-name)
   :memory-write (gen-set gen-name)
   :seal-kids    (gen-set gen-name)
   :enclaves     (gen-set gen-name)
   :may-spawn?   gen/boolean
   :max-depth    gen-bound
   :budget-usd   gen-bound})

(def gen-grant
  "A partial grant: any subset of dimensions, each with a generated value."
  (gen/bind (gen/fmap set (gen/vector (gen/elements (keys g/dimensions)) 0 8))
            (fn [ks]
              (if (empty? ks)
                (gen/return {})
                (apply gen/hash-map (mapcat (fn [k] [k (gen-dimension-value k)]) ks))))))

(def gen-request
  (gen/one-of
   [(gen/fmap (fn [[t c]] {:capability :tool :tool t :command c})
              (gen/tuple (gen/elements ["memory" "kanban" "agent" "hivemind"])
                         (gen/elements [nil "add" "search" "list" "spawn" "ask"])))
    (gen/fmap (fn [s] {:capability :memory-read :scope s}) gen-name)
    (gen/fmap (fn [s] {:capability :memory-write :scope s}) gen-name)
    (gen/fmap (fn [s] {:capability :seal-kid :kid s}) gen-name)
    (gen/fmap (fn [s] {:capability :enclave :enclave s}) gen-name)
    (gen/fmap (fn [d] {:capability :spawn :depth d}) (gen/choose 0 6))
    (gen/fmap (fn [u] {:capability :spend :usd u}) (gen/choose 0 6))]))

(defn- ok-val [res] (when (r/ok? res) (:ok res)))

;; =============================================================================
;; Laws
;; =============================================================================

(defspec subset-law 300
  (prop/for-all [p gen-grant q gen-grant]
    (let [res (g/attenuate p q)]
      (if (r/ok? res)
        (g/subset? (:ok res) p)
        (= :grant/widening (:error res))))))

(defspec subset-law-means-fewer-permissions 300
  (prop/for-all [p gen-grant q gen-grant req gen-request]
    (let [res (g/attenuate p q)]
      (or (r/err? res)
          (not (g/permits? (:ok res) req))
          (g/permits? p req)))))

(defspec meet-is-always-a-legal-child 300
  (prop/for-all [p gen-grant q gen-grant]
    (let [res (g/attenuate p (g/meet p q))]
      (and (r/ok? res) (g/subset? (:ok res) p) (g/subset? (:ok res) (g/normalize q))))))

(defspec share-is-identity 200
  (prop/for-all [p gen-grant]
    (= (g/normalize p) (ok-val (g/attenuate p nil)))))

(defspec attenuate-is-idempotent 300
  (prop/for-all [p gen-grant q gen-grant]
    (let [once (g/attenuate p q)]
      (or (r/err? once)
          (= (:ok once) (ok-val (g/attenuate (:ok once) q)))))))

(defspec attenuate-is-monotone 300
  (prop/for-all [p1 gen-grant p2 gen-grant q gen-grant]
    (let [small (g/meet p1 p2)
          a     (g/attenuate small q)
          b     (g/attenuate p1 q)]
      (or (r/err? a)
          (and (r/ok? b) (g/subset? (:ok a) (:ok b)))))))

(defspec unrestricted-is-the-identity 200
  (prop/for-all [p gen-grant]
    (and (= (g/normalize p) (g/meet g/unrestricted p) (g/meet p g/unrestricted))
         (g/subset? p g/unrestricted)
         (= (g/normalize p) (ok-val (g/attenuate g/unrestricted p))))))

(defspec unrestricted-permits-everything 200
  (prop/for-all [req gen-request]
    (and (g/permits? g/unrestricted req) (g/permits? nil req) (g/permits? {} req))))

(defspec widening-is-denied-and-named 300
  (prop/for-all [p gen-grant q gen-grant]
    (let [wider (g/excess p (merge (g/normalize p) q))
          res   (g/attenuate p q)]
      (if (seq wider)
        (and (= :grant/widening (:error res))
             (= (set (map :dimension wider)) (set (map :dimension (:grant/wider res))))
             (every? #(.contains ^String (:message res) (name (:dimension %))) wider))
        (r/ok? res)))))

(defspec wire-round-trips 200
  (prop/for-all [p gen-grant]
    (= (g/normalize p) (g/normalize (g/from-wire (g/->wire p))))))

;; =============================================================================
;; Examples
;; =============================================================================

(deftest examples
  (testing "a tool name covers its commands, not the other way round"
    (is (g/permits? {:tools #{"memory"}} {:capability :tool :tool "memory" :command "add"}))
    (is (not (g/permits? {:tools #{"memory:search"}} {:capability :tool :tool "memory" :command "add"})))
    (is (r/ok? (g/attenuate {:tools #{"memory"}} {:tools #{"memory:search"}})))
    (is (= :grant/widening (:error (g/attenuate {:tools #{"memory:search"}} {:tools #{"memory"}})))))
  (testing "spawn checks the flag and the depth ceiling"
    (is (not (g/permits? {:may-spawn? false} {:capability :spawn :depth 1})))
    (is (not (g/permits? {:max-depth 1} {:capability :spawn :depth 2})))
    (is (g/permits? {:max-depth 2} {:capability :spawn :depth 2})))
  (testing "unknown dimensions and capabilities fail closed"
    (is (= :grant/unknown-dimension (:error (g/attenuate {} {:root? true}))))
    (is (not (g/permits? {} {:capability :launch-missiles}))))
  (testing "from-wire reads JSON shapes"
    (is (= {:tools #{"memory"} :may-spawn? false :max-depth :unbounded}
           (g/from-wire {"tools" ["memory"] "may_spawn" false "max_depth" "unbounded"})))))

;; =============================================================================
;; Mutation witnesses
;; =============================================================================

(defn- law-checks []
  (is (= :grant/widening (:error (g/attenuate {:tools #{"memory"}} {:tools :all}))))
  (is (= :grant/widening (:error (g/attenuate {:budget-usd 1} {:budget-usd 5}))))
  (is (= :grant/widening (:error (g/attenuate {:may-spawn? false} {:may-spawn? true}))))
  (is (= {:ok (g/normalize {:tools #{"memory"}})} (g/attenuate {:tools #{"memory"}} nil)))
  (is (= (g/normalize {:tools #{"kanban"}}) (:ok (g/attenuate {} {:tools #{"kanban"}}))))
  (is (g/subset? {:memory-read #{"a"}} {:memory-read #{"a" "b"}}))
  (is (not (g/subset? {:memory-read #{"a" "c"}} {:memory-read #{"a" "b"}})))
  (is (not (g/permits? {:memory-write #{"a"}} {:capability :memory-write :scope "b"})))
  (is (g/permits? {:memory-write #{"a"}} {:capability :memory-write :scope "a"})))

(deftest-mutations attenuate-mutants-caught
  hive-agent.loop.grant/attenuate
  [["clips instead of refusing" (fn [p q] (r/ok (g/meet p (merge (g/normalize p) q))))]
   ["takes the request whole"   (fn [p q] (r/ok (g/normalize (merge (g/normalize p) q))))]
   ["ignores the request"       (fn [p _] (r/ok (g/normalize p)))]
   ["share means unrestricted"  (fn [p q] (if (nil? q) (r/ok g/unrestricted)
                                              (r/ok (g/normalize (merge (g/normalize p) q)))))]]
  law-checks)

(def ^:private original-excess g/excess)

(deftest-mutations excess-mutants-caught
  hive-agent.loop.grant/excess
  [["never wider" (fn [_ _] [])]
   ["swapped"     (fn [p c] (original-excess c p))]]
  law-checks)

(deftest-mutations refusal-mutants-caught
  hive-agent.loop.grant/refusal
  [["always permits" (fn [_ _] nil)]
   ["always refuses" (fn [_ _] {:message "no"})]]
  law-checks)
