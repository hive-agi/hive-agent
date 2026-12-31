(ns hive-agent.kg.extractor.contract-test
  "hive-agent.kg.extractor: trifectas from the contracts of the two node
   extractors. The contract schemas draw every tool with its own extractor plus
   a generic one, and JSON, map and garbage arguments."
  (:require [clojure.string :as str]
            [hive-agent.kg.extractor :as extractor]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [malli.core]))

(def ^:private in-of
  "The :cat input of a contracted var's single arity."
  (fn [sym] (second (malli.core/form (:schema (get-in (malli.core/function-schemas)
                                                      ['hive-agent.kg.extractor sym]))))))

(def ^:private expected-type
  {"read_file" :file-state "grep" :search-result "glob_files" :search-result
   "bash" :command-result "file_write" :file-mutation})

(deftrifecta-from-schema extract-tool-node
  hive-agent.kg.extractor/extract-tool-node
  {:in          (in-of 'extract-tool-node)
   :out         [:map [:type :keyword] [:content :string] [:turn :int] [:meta :map]]
   ;; the node type follows the tool name; the turn is carried through; the
   ;; content is capped at 500 chars
   :rel         (fn [[tc _ turn] node]
                  (and (= (:type node) (get expected-type (get-in tc [:function :name]) :tool-result))
                       (= turn (:turn node))
                       (<= (count (:content node)) 500)))
   :classify        (fn [_ node] (:type node))
   :classify-domain #{:file-state :search-result :command-result :file-mutation :tool-result}
   :golden-path "test/golden/kg/extractor/extract-tool-node.edn"
   ;; file_write is one tool of the schema's enum among many generic ones, so
   ;; :file-mutation draws ~4% of inputs: at 300 tests it reached 13 in the
   ;; staging-gate run 62867, under the coverage floor of 15, and the gate
   ;; flipped with the draw. 800 tests (about 35 expected) put every variant
   ;; well clear of the floor.
   :num-tests   800})

(deftrifecta-from-schema extract-reasoning-node
  hive-agent.kg.extractor/extract-reasoning-node
  {:in          (in-of 'extract-reasoning-node)
   :out         [:maybe [:map [:type [:= :reasoning]] [:content :string] [:turn :int] [:meta :map]]]
   ;; blank content yields no node; otherwise a :reasoning node at that turn
   :rel         (fn [[content turn] node]
                  (if (str/blank? content)
                    (nil? node)
                    (and (= turn (:turn node)) (= content (:content node)))))
   :golden-path "test/golden/kg/extractor/extract-reasoning-node.edn"
   :num-tests   200})
