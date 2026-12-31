(ns hive-agent.swarm.claim.grant-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.claim.grant :as grant]
            [hive-agent.swarm.claim.span :as span]))

(def ^:private f "/repo/src/app/core.clj")

(defn- body [qn] (span/form-span f qn :body))
(defn- held [agent s] (assoc (span/span s) :claim/slave agent))
(defn- request [agent & spans] {:request/agent agent :request/spans (vec spans)})

(defn- agents [xs] (mapv :request/agent xs))

;; =============================================================================
;; Golden
;; =============================================================================

(deftest a-free-request-is-granted
  (let [r (request "a" (body "n/x"))]
    (is (= {:granted [r] :waiting []} (grant/decide [] [r])))))

(deftest a-held-span-keeps-its-requester-waiting-and-names-the-holder
  (let [r   (request "a" (body "n/x"))
        out (grant/decide [(held "z" (body "n/x"))] [r])]
    (is (empty? (:granted out)))
    (is (= r (-> out :waiting first :request)))
    (is (= "z" (-> out :waiting first :blocked-by first :held-by)))))

(deftest a-request-is-granted-whole-or-not-at-all
  (let [out (grant/decide [(held "z" (body "n/y"))]
                          [(request "a" (body "n/x") (body "n/y"))
                           (request "b" (body "n/x"))])]
    (is (empty? (:granted out)) "a waits, and its reservation on n/x keeps b behind it")
    (is (= ["a" "b"] (agents (map :request (:waiting out)))))))

(deftest unfair-lets-a-later-request-pass-a-waiting-one
  (let [out (grant/decide [(held "z" (body "n/y"))]
                          [(request "a" (body "n/x") (body "n/y"))
                           (request "b" (body "n/x"))]
                          {:fair? false})]
    (is (= ["b"] (agents (:granted out))))
    (is (= ["a"] (agents (map :request (:waiting out)))))))

(deftest a-later-request-on-other-forms-is-granted-past-a-waiter
  (let [out (grant/decide [(held "z" (body "n/x"))]
                          [(request "a" (body "n/x"))
                           (request "b" (body "n/w"))])]
    (is (= ["b"] (agents (:granted out))))
    (is (= ["a"] (agents (map :request (:waiting out)))))))

(deftest two-requests-for-one-form-grant-the-first
  (let [out (grant/decide [] [(request "a" (body "n/x")) (request "b" (body "n/x"))])]
    (is (= ["a"] (agents (:granted out))))
    (is (= "a" (-> out :waiting first :blocked-by first :held-by)))))

(deftest an-agent-is-never-blocked-by-its-own-claim
  (is (= ["a"] (agents (:granted (grant/decide [(held "a" (body "n/x"))]
                                               [(request "a" (body "n/x"))]))))))

(deftest a-signature-request-waits-on-a-held-caller
  (let [callers-fn {"n/x" ["n/y"]}
        r          (request "a" (span/form-span f "n/x" :signature))]
    (is (empty? (:granted (grant/decide [(held "z" (body "n/y"))] [r]
                                        {:callers-fn callers-fn}))))
    (is (= ["a"] (agents (:granted (grant/decide [(held "z" (body "n/y"))] [r])))))))

;; =============================================================================
;; Properties
;; =============================================================================

(def ^:private qns ["n/a" "n/b" "n/c" "n/d"])

(def ^:private gen-request
  (gen/let [agent (gen/elements ["a" "b" "c" "d"])
            spans (gen/vector (gen/fmap body (gen/elements qns)) 1 3)]
    {:request/agent agent :request/spans (vec (distinct spans))}))

(def ^:private gen-held
  (gen/vector (gen/let [agent (gen/elements ["y" "z"])
                        qn    (gen/elements qns)]
                (held agent (body qn)))
              0 3))

(defspec every-request-is-decided-exactly-once 200
  (prop/for-all [hs gen-held
                 rs (gen/vector gen-request 0 6)
                 fair? gen/boolean]
    (let [out (grant/decide hs rs {:fair? fair?})]
      (= (frequencies rs)
         (frequencies (concat (:granted out) (map :request (:waiting out))))))))

(defspec granted-requests-never-collide 200
  (prop/for-all [hs gen-held
                 rs (gen/vector gen-request 0 6)
                 fair? gen/boolean]
    (let [granted (:granted (grant/decide hs rs {:fair? fair?}))
          rows    (fn [r] (map #(held (:request/agent r) %) (:request/spans r)))
          taken   (into (vec hs) (mapcat rows) granted)]
      (every? (fn [r]
                (every? #(empty? (span/conflicts nil taken % (:request/agent r)))
                        (:request/spans r)))
              granted))))

(defspec a-fair-grant-never-passes-an-earlier-waiter-it-collides-with 200
  (prop/for-all [hs gen-held
                 rs (gen/vector gen-request 0 6)]
    (let [out     (grant/decide hs rs)
          waiting (set (map :request (:waiting out)))
          rows    (fn [r] (map #(held (:request/agent r) %) (:request/spans r)))]
      (every? (fn [[i r]]
                (or (waiting r)
                    (let [earlier (mapcat rows (filter waiting (take i rs)))]
                      (every? #(empty? (span/conflicts nil earlier % (:request/agent r)))
                              (:request/spans r)))))
              (map-indexed vector rs)))))
