(ns hive-agent.compress.contract-test
  "Contracts of hive-agent.compress.*: a trifecta (property + golden + mutation)
   synthesised from the registered schema for each pure function worth one, and
   the coverage gate that keeps the namespace group contracted."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [hive-agent.compress.dictionary :as dictionary]
            [hive-agent.compress.mask :as mask]
            [hive-agent.compress.observations :as obs]
            [hive-agent.compress.prune]
            [hive-agent.compress.schema :as schema]
            [hive-agent.compress.stats :as stats]
            [hive-agent.compress.tool-output :as tool-output]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

;; =============================================================================
;; Trifectas from the registered schemas
;; =============================================================================

(deftrifecta-from-schema stats-add-mask
  hive-agent.compress.stats/add-mask
  {:in          [:cat [:maybe schema/Stats] schema/MaskPass]
   :out         schema/Stats
   :rel         (fn [[before pass] after]
                  (let [before (or before stats/empty-stats)]
                    (and (>= (:mask-evicted after) (:mask-evicted before))
                         (= (:mask-firings after)
                            (+ (:mask-firings before) (if (pos? (:masked pass)) 1 0))))))
   :golden-path "test/golden/compress/contract-stats-add-mask.edn"
   :num-tests   100})

(def ^:private EncodedOrPlain
  "Text as decode receives it: a REAL dictionary encoding (built by `encode`
   over repeated long lines, so it carries the HIVE-DICT marker and reaches the
   expand path), plain text, or nil."
  [:maybe
   [:or
    [:string {:gen/schema [:vector {:min 8 :max 24}
                           [:enum "a long repeated line aaaaaaaa"
                            "another long repeated line bbbbbbbb"]]
              :gen/fmap   (fn [lines] (dictionary/encode (str/join "\n" lines)))}]
    :string]])

(def ^:private dict-marker "\u001eHIVE-DICT-")

(deftrifecta-from-schema dictionary-decode
  hive-agent.compress.dictionary/decode
  {:in          [:cat EncodedOrPlain]
   :out         [:maybe :string]
   ;; unmarked text (and nil) is returned as it came; marked text is really
   ;; expanded: the output differs and no longer carries the marker.
   :rel         (fn [[s] out]
                  (if (and s (str/starts-with? s dict-marker))
                    (and (not= s out) (not (str/starts-with? out dict-marker)))
                    (= s out)))
   :golden-path "test/golden/compress/contract-dictionary-decode.edn"
   :num-tests   100})

(deftrifecta-from-schema observation-handle
  hive-agent.compress.observations/handle
  {:in          [:cat :string]
   :out         schema/Handle
   :rel         (fn [[id] h] (= h (obs/handle id)))
   :golden-path "test/golden/compress/contract-observation-handle.edn"
   :num-tests   100})

(deftrifecta-from-schema observation-needles
  hive-agent.compress.observations/needles
  {:in          [:cat [:maybe :string]]
   :out         [:maybe [:vector :string]]
   :rel         (fn [_ out] (every? #(= % (str/lower-case %)) out))
   :num-tests   100})

(deftrifecta-from-schema tool-output-collapse-repeats
  hive-agent.compress.tool-output/collapse-repeats
  {:in          [:cat schema/Lines]
   :out         [:vector :string]
   :rel         (fn [[lines] out] (<= (count out) (count lines)))
   :golden-path "test/golden/compress/contract-collapse-repeats.edn"
   :num-tests   100})

(deftrifecta-from-schema mask-estimate-tokens
  hive-agent.compress.mask/estimate-tokens
  ;; Inputs of at least 8 chars so every golden output is non-zero: a
  ;; (constantly 0) mutant must differ from the snapshot.
  {:in          [:cat [:string {:min 8 :max 80}]]
   :out         schema/Tokens
   :rel         (fn [[s] n] (and (= n (quot (count s) 4)) (pos? n)))
   :golden-path "test/golden/compress/contract-estimate-tokens.edn"
   :num-tests   100})

;; =============================================================================
;; The contracts hold on the data the loop really sends
;; =============================================================================

(deftest the-contracts-accept-a-real-history
  (let [history [{:role "user" :content "task"}
                 {:role "assistant" :content ""
                  :tool_calls [{:id "c0" :type "function"
                                :function {:name "read_file" :arguments "{\"path\":\"x\"}"}}]}
                 {:role "tool" :tool_call_id "c0" :content "alpha\nbeta"}]]
    (is (m/validate schema/Messages history))
    (is (m/validate schema/Stats stats/empty-stats))
    (is (m/validate schema/Handle (obs/handle "c0")))
    (is (m/validate schema/Tokens (mask/messages-tokens history)))
    (is (m/validate schema/MaskResult (mask/apply-mask history nil 32000
                                                       {:handle-of obs/handle :put! (fn [h _] h)})))
    (is (m/validate schema/RetrieveAnswer (obs/retrieve "nobody" {:handle "x"})))
    (is (= "alpha" (dictionary/decode "alpha")))
    (is (= [] (tool-output/collapse-repeats [])))))

;; =============================================================================
;; Coverage gate
;; =============================================================================

(deftest-contract-coverage compress-contract-coverage
  {:paths  ["src/hive_agent/compress"]
   :exempt {}})
