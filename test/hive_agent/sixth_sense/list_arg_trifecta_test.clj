;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.list-arg-trifecta-test
  "Trifecta (golden + property + mutation) for mcp-tool/list-arg, the
   decoder of the list-valued `ss` receptor args (projects, classes).

   Measured 2026-10-03: `ss recent projects=[\"hive-agent\"]` and
   `classes=[\"completed\"]` answered {:senses []} while the string spelling
   answered. The client's cached swarm schema predated the addon fold, so it
   sent the JSON array as TEXT, and the receptor filtered on the project
   literally named [\"hive-agent\"]. A filter that silently answers nothing
   reads as \"no ling needs you\"."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.mcp-tool :as mt]))

(def gen-id
  "A project id or class name: no comma, no surrounding blanks."
  (gen/fmap #(str "p-" %) (gen/not-empty gen/string-alphanumeric)))

(def gen-ids (gen/not-empty (gen/vector gen-id 1 5)))

(def gen-encoded
  "One list of ids in any of the spellings a client sends."
  (gen/let [ids gen-ids
            enc (gen/elements [:vector :json-text :comma-text :spaced-comma])]
    (case enc
      :vector       ids
      :json-text    (json/write-str ids)
      :comma-text   (str/join "," ids)
      :spaced-comma (str/join " , " ids))))

(defn- decoded?
  "The output is a vector of plain ids: never JSON syntax, never blank."
  [out]
  (and (vector? out)
       (seq out)
       (every? (fn [id]
                 (and (string? id)
                      (not (str/blank? id))
                      (not-any? #(str/includes? id %) ["[" "]" "\"" ","])))
               out)))

(deftrifecta list-arg
  hive-agent.sixth-sense.mcp-tool/list-arg
  {:golden-path "test/golden/ss-list-arg.edn"
   :cases       {:nil          nil
                 :blank        "   "
                 :vector       ["hive-agent" "hive-mcp"]
                 :set          #{"hive-agent"}
                 :json-text    "[\"hive-agent\",\"hive-mcp\"]"
                 :json-classes "[\"completed\", \"error\"]"
                 :comma-text   "hive-agent, hive-mcp"
                 :single       "hive-agent"
                 :bad-json     "[not json"
                 :blank-items  ["" " " "hive-agent"]}
   :gen         gen-encoded
   :pred        decoded?
   :num-tests   300
   :mutations   [["identity (pre-fix)"   identity]
                 ["no JSON decoding"     (fn [v] (if (string? v) [v] v))]
                 ["no comma splitting"   (fn [v] (if (and (string? v) (not (str/starts-with? v "[")))
                                                   [v]
                                                   (mt/list-arg v)))]
                 ["keeps blank items"    (fn [v] (if (sequential? v) (vec v) (mt/list-arg v)))]]})

(defspec every-spelling-decodes-to-the-same-ids 300
  (prop/for-all [ids gen-ids]
    (= ids
       (mt/list-arg ids)
       (mt/list-arg (json/write-str ids))
       (mt/list-arg (str/join "," ids))
       (mt/list-arg (str/join " , " ids)))))

(deftest a-json-text-filter-matches-the-ling-it-names
  (testing "projects and classes sent as JSON text reach the receptor as ids"
    (let [seen (atom nil)
          port {:recent (fn [opts] (reset! seen opts) [])}]
      (mt/handle-recent port {:projects "[\"hive-agent\"]" :classes "[\"completed\"]" :limit 1})
      (is (= #{"hive-agent"} (:receptor/projects (core/->receptor (:receptor @seen)))))
      (is (= #{:sense/completed} (:receptor/classes (core/->receptor (:receptor @seen))))))))
