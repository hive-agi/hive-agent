(ns hive-agent.loop.transcript.jsonl-writer-test
  "Integration tests for JSONL writer adapter.
   These tests exercise file I/O — transcript creation, append, read-back."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.generators.core :as hg]
            [hive-test.properties :refer [defprop-roundtrip defprop-total]]
            [hive-agent.loop.transcript.jsonl-writer :as writer]
            [hive-agent.loop.transcript.domain :as domain]
            [hive-contracts.agent.ports :as proto]
            [clojure.data.json :as json]
            [clojure.java.io :as io])
  (:import [java.io File]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-transcript-entry
  "Generator for transcript entry maps with :role, :content, :turn, :timestamp."
  (gen/let [role      (gen/elements ["user" "assistant" "tool" "system"])
            content   hg/gen-non-blank-string
            turn      (gen/choose 0 100)
            timestamp (gen/choose 1700000000000 1800000000000)]
    {:role role :content content :turn turn :timestamp timestamp}))

(def gen-transcript-entry-positive-turn
  "Generator for entries with turn >= 1 (realistic — turns start at 1)."
  (gen/let [role      (gen/elements ["user" "assistant" "tool" "system"])
            content   hg/gen-non-blank-string
            turn      (gen/choose 1 100)
            timestamp (gen/choose 1700000000000 1800000000000)]
    {:role role :content content :turn turn :timestamp timestamp}))

(def gen-cursor
  "Generator for transcript cursor maps."
  (gen/let [turn (gen/choose 0 100)]
    {:turn turn}))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- temp-jsonl-path
  "Generate a unique temp path for JSONL test files."
  []
  (str "/tmp/hive-transcripts/prop-test-" (System/nanoTime) "-" (rand-int 100000) ".jsonl"))

(defn- cleanup-file!
  "Delete a file if it exists."
  [path]
  (let [f (File. ^String path)]
    (when (.exists f) (.delete f))))

(defn- encode-jsonl
  "Write entries to a temporary JSONL file. Returns path string."
  [entries]
  (let [path (temp-jsonl-path)]
    (.mkdirs (File. "/tmp/hive-transcripts"))
    (doseq [e entries]
      (spit path (str (json/write-str e) "\n") :append true))
    path))

(defn- decode-jsonl
  "Read all entries from a JSONL file, then delete it. Returns vector of maps."
  [path]
  (try
    (let [f (File. ^String path)]
      (if (.exists f)
        (with-open [rdr (io/reader f)]
          (mapv #(json/read-str % :key-fn keyword) (line-seq rdr)))
        []))
    (finally
      (cleanup-file! path))))

;; =============================================================================
;; Property: JSONL roundtrip (file I/O integration)
;; =============================================================================

(defprop-roundtrip transcript-jsonl-roundtrip
  encode-jsonl decode-jsonl
  (gen/vector gen-transcript-entry 0 10)
  {:num-tests 50})

;; =============================================================================
;; Property: transcript-since totality
;; =============================================================================

(defprop-total transcript-since-total
  (fn [cursor]
    (let [t (writer/make-jsonl-transcript (str "total-" (System/nanoTime)))]
      (proto/transcript-since t cursor)))
  gen-cursor
  {:num-tests 50})

;; =============================================================================
;; Property: transcript-since {:turn 0} returns ALL entries
;; =============================================================================

(defspec transcript-since-turn-zero-returns-all 50
  (prop/for-all [entries (gen/vector gen-transcript-entry-positive-turn 1 10)]
    (let [agent-id (str "turn0-" (System/nanoTime) "-" (rand-int 100000))
          t        (writer/make-jsonl-transcript agent-id)
          path     (:path t)]
      (try
        ;; Write entries (all have turn >= 1)
        (doseq [e entries]
          (spit path (str (json/write-str e) "\n") :append true))
        ;; transcript-since {:turn 0} filters (> turn 0), so all entries match
        (let [result (proto/transcript-since t {:turn 0})]
          (= (count entries) (count result)))
        (finally
          (cleanup-file! path))))))

;; =============================================================================
;; Property: transcript-since {:turn N} returns only entries with turn > N
;; =============================================================================

(defspec transcript-since-turn-n-filters 50
  (prop/for-all [entries (gen/vector gen-transcript-entry 1 20)
                 n       (gen/choose 0 50)]
    (let [agent-id (str "turnn-" (System/nanoTime) "-" (rand-int 100000))
          t        (writer/make-jsonl-transcript agent-id)
          path     (:path t)]
      (try
        (doseq [e entries]
          (spit path (str (json/write-str e) "\n") :append true))
        (let [result   (proto/transcript-since t {:turn n})
              expected (filterv #(> (:turn %) n) entries)]
          (= (count expected) (count result)))
        (finally
          (cleanup-file! path))))))

;; =============================================================================
;; Integration: append-transcript-entry! writes and reads back
;; =============================================================================

(deftest append-and-readback
  (let [agent-id (str "integ-" (System/nanoTime))
        t        (writer/make-jsonl-transcript agent-id)
        path     (:path t)]
    (try
      (writer/append-transcript-entry! t {:role "user" :content "hello"} {:turn 1 :cost-usd 0.001})
      (writer/append-transcript-entry! t {:role "assistant" :content "hi"} {:turn 1 :cost-usd 0.002})
      (let [result (proto/transcript-since t {:turn 0})]
        (is (= 2 (count result)))
        (is (= "user" (:role (first result))))
        (is (= "assistant" (:role (second result)))))
      (finally
        (cleanup-file! path)))))
