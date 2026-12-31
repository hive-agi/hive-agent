(ns hive-agent.kg.edge-proposals.contract-test
  "hive-agent.kg.edge-proposals: goldens over both detection heuristics on a
   seeded in-memory AtomStore (the IConversationalKGStore port). The flush is
   not exercised here: it reaches the host's global KG and hivemind."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.kg.edge-proposals :as ep]
            [hive-agent.kg.store :as store]
            [hive-test.golden :refer [deftest-golden]]))

(defn- seeded-store []
  (let [s (store/create-store)]
    (store/add-node! s :file-state "a" 1 {:path "src/a.clj"})
    (store/add-node! s :file-mutation "b" 1 {:path "src/b.clj"})
    (store/add-node! s :file-state "a again" 3 {:path "src/a.clj"})
    (store/add-node! s :file-mutation "b again" 4 {:path "src/b.clj"})
    (store/add-node! s :file-mutation "c" 4 {:path "src/c.clj"})
    (store/add-node! s :reasoning "look at /src/a.clj and /docs/x.md" 1)
    (store/add-node! s :reasoning "so /src/a.clj needs /docs/x.md" 2)
    (store/add-node! s :reasoning "unrelated" 3)
    s))

(defn- project [proposals]
  (->> proposals
       (map #(update % :shared-paths (fn [p] (some-> p sort vec))))
       (sort-by (juxt :from :to))
       vec))

(deftest-golden detection-heuristics
  "test/golden/kg/edge-proposals/detect.edn"
  (let [s (seeded-store)]
    {:file-dependencies (project (ep/detect-file-dependencies s))
     :concept-links     (project (ep/detect-concept-links s))
     :empty-store       {:deps  (ep/detect-file-dependencies (store/create-store))
                         :links (ep/detect-concept-links (store/create-store))}}))

(deftest collect-adds-what-the-heuristics-found
  (reset! ep/pending-proposals [])
  (let [s (seeded-store)
        n (ep/collect-proposals! s)]
    (is (= n (count @ep/pending-proposals)))
    (is (pos? n))
    (reset! ep/pending-proposals [])))
