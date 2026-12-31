(ns hive-agent.loop.transcript.layout-test
  "Trifecta for the transcript path algebra, plus the cross-backend
   conformance claim it exists to make true: every backend that accepts
   :root/:project-id/:agent-id must put the store in the SAME directory."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-dsl.result :as r]
            [hive-agent.loop.transcript.layout :as layout]
            [hive-agent.loop.transcript.store :as tstore]))

;; =============================================================================
;; store-dir
;; =============================================================================

(defn store-dir-rel
  "The directory names exactly the three coordinates, in order, and a blank or
   absent project collapses to the default segment."
  [{:keys [root project-id agent-id]} dir]
  (and (str/starts-with? dir (str root "/"))
       (str/ends-with? dir (str "/" agent-id))
       (= dir (str root "/" (layout/project-segment project-id) "/" agent-id))
       (if (str/blank? (str project-id))
         (str/includes? dir (str "/" layout/default-project-id "/"))
         true)))

(deftrifecta-from-schema store-dir layout/store-dir
  {:in        layout/StoreCoords
   :out       [:string {:min 3}]
   :rel       store-dir-rel
   :mutation  false
   :num-tests 300})

;; :mutation false is deliberate: a bare string :out yields no schema-derived
;; mutants, and the non-vacuity guard fails loud rather than passing silently.
;; The teeth for store-dir live in store-dir-rel.

(deftest project-segment-test
  (testing "nil, empty and whitespace all collapse to the default segment"
    (doseq [p [nil "" "   " "\t"]]
      (is (= layout/default-project-id (layout/project-segment p)))))
  (testing "a real scope survives verbatim"
    (is (= "hive" (layout/project-segment "hive")))
    (is (= "hive" (layout/project-segment " hive ")))))

(deftest legacy-layout-test
  (testing "the legacy layout is a sibling segment, not a project"
    (is (= "/r/datahike" (layout/legacy-root "/r")))
    (is (= "/r/datahike/a1" (layout/legacy-store-dir "/r" "a1")))
    (testing "the two coordinate systems SHARE one directory level, so the
              legacy segment is a reserved project-id"
      (is (= (layout/legacy-store-dir "/r" "a1")
             (layout/store-dir {:root "/r" :project-id "datahike" :agent-id "a1"})))
      (is (layout/reserved-project-id? "datahike"))
      (is (layout/reserved-project-id? " datahike "))
      (is (not (layout/reserved-project-id? "hive")))
      (is (not (layout/reserved-project-id? nil))))))

(deftest store-id-is-charset-independent-test
  (testing "the store UUID is a function of the agent-id alone"
    (is (= (layout/store-id "a1") (layout/store-id "a1")))
    (is (not= (layout/store-id "a1") (layout/store-id "a2")))
    (testing "pinned to UTF-8, so a rebound default charset cannot move it"
      (is (= (java.util.UUID/nameUUIDFromBytes (.getBytes "transcript-a1" "UTF-8"))
             (layout/store-id "a1"))))))

(tc/defspec store-dir-round-trips-the-agent-id 200
  (prop/for-all [root  (gen/not-empty gen/string-alphanumeric)
                 proj  (gen/one-of [(gen/return nil) (gen/not-empty gen/string-alphanumeric)])
                 agent (gen/not-empty gen/string-alphanumeric)]
    (let [dir (layout/store-dir {:root (str "/" root) :project-id proj :agent-id agent})]
      (= agent (last (str/split dir #"/"))))))

;; =============================================================================
;; Cross-backend conformance
;; =============================================================================

(def ^:private conformant-backends
  "Backends that accept partition coordinates. :jsonl-legacy is excluded on
   purpose — it is a file writer, not a partitioned store."
  [:datalevin :datahike])

(defn- tmp-root []
  (str (System/getProperty "java.io.tmpdir") "/hive-agent-layout-" (System/nanoTime)))

(deftest backends-agree-on-the-partition-path-test
  (testing ":root + :project-id land every backend in <root>/<project-id>/<agent-id>"
    (let [agent-id "conf-agent"
          skipped  (atom [])]
      (doseq [backend conformant-backends]
        (let [root (tmp-root)
              want (layout/store-dir {:root root :project-id "proj" :agent-id agent-id})
              res  (tstore/make-store backend {:agent-id agent-id :root root :project-id "proj"})]
          (if (r/err? res)
            (swap! skipped conj [backend (:error res)])
            (try
              (is (.isDirectory (io/file want))
                  (str (name backend) " did not create " want))
              (finally (tstore/close! (:ok res)))))))
      (when (seq @skipped)
        (println "  [conformance] backends unavailable, arm not run:" @skipped))
      (is (< (count @skipped) (count conformant-backends))
          "no backend was available — the conformance claim was never tested"))))
