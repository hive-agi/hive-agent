(ns hive-agent.swarm.kinship-test
  "The kinship rules: what one ling is to another, who may lend, who may extend
   a lease, and that a run resumed under a new name keeps its family. The plain
   walk of `lineage/closure` is the oracle for the generated trees."
  (:require [clojure.test :refer [are deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.sixth-sense.lineage :as lineage]
            [hive-agent.swarm.kinship :as kinship]))

(def ^:private parents
  {"lead"     "coordinator:7"
   "peer"     "coordinator:7-hive"
   "kid-a"    "lead"
   "kid-b"    "lead"
   "grandkid" "kid-a"
   "stranger" "coordinator:other"})

(defn- kind [parents viewer id]
  (get (kinship/relations parents viewer [id]) (kinship/canonical-id id)))

(deftest what-one-ling-is-to-another
  (are [viewer id expected] (= expected (kind parents viewer id))
    "kid-a"         "lead"          :parent
    "lead"          "kid-a"         :child
    "kid-a"         "kid-b"         :sibling
    "lead"          "peer"          :sibling
    "lead"          "coordinator:7" :parent
    "lead"          "grandkid"      :descendant
    "coordinator:7" "grandkid"      :descendant
    "coordinator:7" "peer"          :child
    "lead"          "lead"          :self
    "kid-a"         "coordinator:7" nil
    "kid-a"         "peer"          nil
    "lead"          "stranger"      nil
    "ghost"         "lead"          nil
    nil             "lead"          nil))

(deftest parents-children-and-siblings-lend
  (is (= #{"lead" "kid-b" "grandkid"}
         (kinship/lenders parents "kid-a" (cons "coordinator:7" (keys parents)))))
  (is (= #{} (kinship/lenders parents "ghost" (keys parents)))))

(deftest only-an-ancestor-extends-a-lease
  (are [who id may?] (= may? (kinship/may-extend? parents who id))
    "lead"               "kid-a"    true
    "lead"               "grandkid" true
    "coordinator:7-hive" "grandkid" true
    "kid-a"              "lead"     false
    "kid-a"              "kid-b"    false
    "kid-a"              "kid-a"    false
    "stranger"           "kid-a"    false
    nil                  "kid-a"    false))

(deftest a-resumed-run-keeps-the-family-of-the-run-it-continues
  (let [resumed (assoc parents "lead-wg1" "coordinator:7" "late" "lead-wg1")]
    (testing "it is the parent of the lings spawned before it parked"
      (is (= :child (kind resumed "lead-wg1" "kid-a")))
      (is (= :descendant (kind resumed "lead-wg1" "grandkid")))
      (is (true? (kinship/may-extend? resumed "lead-wg1" "grandkid")))
      (is (= [["lead" "lead-wg1"] ["coordinator:7"]] (kinship/lineage resumed "kid-a"))))
    (testing "and the lings of both runs are siblings"
      (is (= :sibling (kind resumed "kid-a" "late") (kind resumed "late" "kid-a"))))
    (testing "the ended run gains nothing from its successor"
      (is (= [["lead-wg1"] ["coordinator:7"]] (kinship/lineage resumed "late")))
      (is (false? (kinship/may-extend? resumed "lead" "late")))))
  (testing "a name alone is no succession: the recorded parents must agree"
    (is (false? (kinship/may-extend? (assoc parents "lead-wg1" "stranger") "lead-wg1" "kid-a"))))
  (testing "an unknown parent contradicts nothing"
    (is (true? (kinship/may-extend? {"kid" "lead" "lead-wg2" "coordinator:7"} "lead-wg2" "kid"))))
  (testing "the lineage goes on through the later run when the ended one left the registry"
    (is (= [["lead" "lead-wg2"] ["coordinator:7"]]
           (kinship/lineage {"kid" "lead" "lead-wg2" "coordinator:7"} "kid")))))

(deftest a-lineage-reads-nearest-first-and-survives-a-cycle
  (is (= [["kid-a"] ["lead"] ["coordinator:7"]] (kinship/lineage parents "grandkid")))
  (is (= [] (kinship/lineage {} "a") (kinship/lineage nil "a") (kinship/lineage parents nil)))
  (is (= [["b"]] (kinship/lineage {"a" "b" "b" "a"} "a")))
  (is (= [] (kinship/lineage {"a" "a"} "a")))
  (is (= #{"b" "c"} (set (flatten (kinship/lineage {"a" "b" "b" "c" "c" "b"} "a"))))))

(deftest ids-compare-in-one-spelling
  (are [id canon] (= canon (kinship/canonical-id id))
    "coordinator:7-hive"            "coordinator:7"
    "coordinator:618b88f3-hive-mcp" "coordinator:618b88f3"
    "coordinator:33787"             "coordinator:33787"
    "coordinator"                   "coordinator"
    "coordinator-hive"              "coordinator-hive"
    "ling-x:12345"                  "ling-x"
    " ling-x "                      "ling-x"
    "wave-1a2b3c4d-m0"              "wave-1a2b3c4d-m0"
    " "                             nil
    nil                             nil)
  (testing "only a session id is followed by a project: two names are two coordinators"
    (are [id] (= id (kinship/canonical-id id))
      "coordinator:hive-chess"
      "coordinator:hive-mcp"
      "coordinator:host-pressure-test")
    (is (nil? (kind {"kid" "coordinator:hive-chess"} "coordinator:hive-mcp" "kid")))
    (is (= :child (kind {"kid" "coordinator:hive-chess"} "coordinator:hive-chess" "kid")))))

(def ^:private gen-parents
  "A parent map over twelve ids, cycles and all."
  (let [id (gen/fmap #(str "n" %) (gen/choose 0 11))]
    (gen/map id id {:max-elements 12})))

(defspec the-rules-agree-with-the-plain-walk 60
  (prop/for-all [parents gen-parents]
    (let [ids  (map #(str "n" %) (range 12))
          over (fn [who id] (and (not= who id)
                                 (contains? (lineage/closure [who] parents) id)))]
      (every? (fn [who]
                (= (into #{} (filter #(over who %)) ids)
                   (into #{} (filter #(kinship/may-extend? parents who %)) ids)))
              (take 4 ids)))))
