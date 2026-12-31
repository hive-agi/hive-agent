(ns hive-agent.swarm.claim.waits-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.claim.waits :as waits]))

(defn- h [k a] {:key k :agent a})
(defn- w
  ([a k] {:key k :agent a})
  ([a k at] {:key k :agent a :at at}))

;; =============================================================================
;; Golden
;; =============================================================================

(deftest a-waiter-is-blocked-by-the-holder-of-its-key
  (let [db (waits/graph [(h "k1" "b")] [(w "a" "k1")])]
    (is (= #{"b"} (waits/blocked-by db "a")))
    (is (= #{} (waits/blocked-by db "b")))))

(deftest an-agent-never-blocks-itself
  (is (= #{} (waits/blocked-by (waits/graph [(h "k1" "a")] [(w "a" "k1")]) "a")))
  (is (empty? (waits/deadlocks [(h "k1" "a")] [(w "a" "k1")]))))

(deftest a-chain-is-not-a-deadlock
  (is (empty? (waits/deadlocks [(h "k1" "b") (h "k2" "c")]
                               [(w "a" "k1") (w "b" "k2")]))))

(deftest two-agents-waiting-on-each-other-deadlock
  (is (= [["a" "b"]]
         (waits/deadlocks [(h "k1" "b") (h "k2" "a")]
                          [(w "a" "k1") (w "b" "k2")]))))

(deftest a-three-cycle-is-reported-once-in-wait-order
  (is (= [["a" "b" "c"]]
         (waits/deadlocks [(h "k1" "b") (h "k2" "c") (h "k3" "a")]
                          [(w "a" "k1") (w "b" "k2") (w "c" "k3")]))))

(deftest two-separate-cycles-are-both-reported
  (is (= #{["a" "b"] ["c" "d"]}
         (set (waits/deadlocks [(h "k1" "b") (h "k2" "a") (h "k3" "d") (h "k4" "c")]
                               [(w "a" "k1") (w "b" "k2") (w "c" "k3") (w "d" "k4")])))))

(deftest parking-that-closes-a-cycle-is-foreseen
  (let [held    [(h "k1" "b") (h "k2" "a")]
        waiting [(w "a" "k1")]]
    (is (= ["b" "a"] (waits/would-deadlock held waiting "b" ["k2"])))
    (is (nil? (waits/would-deadlock held waiting "c" ["k2"])))
    (is (nil? (waits/would-deadlock held waiting "b" [])))))

(deftest the-victim-holds-the-fewest-keys
  (is (= "b"
         (waits/victim ["a" "b"]
                       [(h "k2" "a") (h "k3" "a") (h "k1" "b")]
                       [(w "a" "k1") (w "b" "k2")]))))

(deftest ties-on-held-keys-yield-the-latest-waiter-then-the-greatest-name
  (let [held [(h "k2" "a") (h "k1" "b")]]
    (is (= "a" (waits/victim ["a" "b"] held [(w "a" "k1" 200) (w "b" "k2" 100)])))
    (is (= "b" (waits/victim ["a" "b"] held [(w "a" "k1") (w "b" "k2")])))))

;; =============================================================================
;; Property: agreement with a plain depth-first search
;; =============================================================================

(def ^:private agents ["a" "b" "c" "d" "e"])
(def ^:private ks ["k1" "k2" "k3" "k4" "k5" "k6"])

(def ^:private gen-facts
  (gen/let [holders (gen/vector (gen/elements agents) (count ks))
            waiting (gen/vector (gen/tuple (gen/elements agents) (gen/elements ks)) 0 8)]
    {:held    (mapv h ks holders)
     :waiting (mapv (fn [[a k]] (w a k)) (distinct waiting))}))

(defn- edges [{:keys [held waiting]}]
  (let [holder (into {} (map (juxt :key :agent)) held)]
    (reduce (fn [g {:keys [agent key]}]
              (let [b (holder key)]
                (if (and b (not= b agent)) (update g agent (fnil conj #{}) b) g)))
            {}
            waiting)))

(defn- on-a-cycle?
  [g a]
  (loop [stack (vec (g a)) seen #{}]
    (cond
      (empty? stack)           false
      (= a (peek stack))       true
      (seen (peek stack))      (recur (pop stack) seen)
      :else                    (recur (into (pop stack) (g (peek stack)))
                                      (conj seen (peek stack))))))

(defspec deadlocks-name-exactly-the-agents-on-a-cycle 200
  (prop/for-all [facts gen-facts]
    (let [g (edges facts)]
      (= (set (filter #(on-a-cycle? g %) agents))
         (set (mapcat identity (waits/deadlocks (:held facts) (:waiting facts))))))))

(defspec every-reported-cycle-is-a-real-wait-chain 200
  (prop/for-all [facts gen-facts]
    (let [g (edges facts)]
      (every? (fn [cycle]
                (and (apply distinct? cycle)
                     (every? (fn [[x y]] (contains? (g x) y))
                             (map vector cycle (concat (rest cycle) [(first cycle)])))))
              (waits/deadlocks (:held facts) (:waiting facts))))))

(deftest the-property-universe-holds-both-outcomes
  (let [sample (gen/sample gen-facts 80)
        found  (map #(seq (waits/deadlocks (:held %) (:waiting %))) sample)]
    (is (some some? found))
    (is (some nil? found))))
