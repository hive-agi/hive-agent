(ns hive-agent.kg.reconstructor.sections-test
  "hive-agent.kg.reconstructor.sections: goldens over each section builder,
   driven by a seeded in-memory AtomStore (the IConversationalKGStore port), at
   a budget that fits everything, one that truncates, and an empty store."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.kg.reconstructor.sections :as sections]
            [hive-agent.kg.store :as store]
            [hive-test.golden :refer [deftest-golden]]))

(defn- seeded-store
  "Two file reads of one path (the second supersedes), a reasoning node, a
   decision and three tool results across three turns."
  []
  (let [s  (store/create-store)
        f1 (store/add-node! s :file-state "File: a.clj (3 lines)\nold" 1 {:path "a.clj"})
        f2 (store/add-node! s :file-state "File: a.clj (4 lines)\nnew" 3 {:path "a.clj"})]
    (store/add-node! s :file-state "File: b.clj (1 lines)\nb" 2 {:path "b.clj"})
    (store/add-edge! s f2 f1 :supersedes)
    (store/add-node! s :reasoning "The bug is in a.clj" 2)
    (store/add-node! s :decision "Rewrite the parser" 3)
    (store/add-node! s :search-result "Grep 'defn': 4 result lines" 1)
    (store/add-node! s :command-result "$ ls\nsrc test" 2)
    (store/add-node! s :file-mutation "Wrote: a.clj" 3)
    s))

(defn- all-sections [s budget]
  {:file-states (sections/build-file-states-section s budget)
   :reasoning   (sections/build-reasoning-section s budget)
   :tools       (sections/build-tool-summaries-section s budget)})

(deftest-golden sections-at-three-budgets
  "test/golden/kg/reconstructor/sections.edn"
  {:roomy  (all-sections (seeded-store) 2000)
   :tight  (all-sections (seeded-store) 14)
   :empty  (all-sections (store/create-store) 2000)})

(deftest a-zero-budget-renders-only-the-header
  (let [s (seeded-store)]
    (is (= "## Known File States\n" (sections/build-file-states-section s 0)))
    (is (= "" (sections/build-reasoning-section (store/create-store) 0)))))
