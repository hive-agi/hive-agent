;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.codec.gemini-schema-test
  "A tool's JSON Schema reaches Gemini as the `Schema` subset it accepts.

   Found live on 2026-12-07: a Code Assist request carrying the hive tool
   catalog was answered 400 `Unknown name \"contentMediaType\"` and `Proto
   field is not repeating` (a list-valued `type`)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.walk :as walk]
            [hive-agent.llm.codec.gemini :as codec]))

(defn- schema-nodes
  "Every schema map of S: S itself, its property schemas, items and anyOf
   alternatives. Property names are not schema nodes."
  [s]
  (when (map? s)
    (concat [s]
            (mapcat schema-nodes (vals (:properties s)))
            (schema-nodes (:items s))
            (mapcat schema-nodes (:anyOf s)))))

(defn- accepted?
  "True when every schema node of S holds only accepted keys, a scalar type
   and a type or an anyOf."
  [s]
  (every? (fn [n]
            (and (every? codec/schema-keys (keys n))
                 (or (string? (:type n)) (seq (:anyOf n)))
                 (not (and (:type n) (:anyOf n)))))
          (schema-nodes s)))

(deftest unknown-keywords-are-dropped
  (let [s (codec/sanitize-schema
           {"type"                 "object"
            "$schema"              "http://json-schema.org/draft-07/schema#"
            "additionalProperties" false
            "properties"           {"blob" {"type"             "string"
                                            "contentMediaType" "image/png"
                                            "contentEncoding"  "base64"}}})]
    (is (accepted? s))
    (is (= {:type "string"} (get-in s [:properties "blob"])))))

(deftest a-list-valued-type-is-one-type-or-alternatives
  (testing "a null member reads as nullable"
    (is (= {:type "string" :nullable true}
           (codec/sanitize-schema {:type ["string" "null"]}))))
  (testing "several types read as anyOf, with no type beside it"
    (is (= {:anyOf [{:type "string"} {:type "integer"}]}
           (codec/sanitize-schema {:type ["string" "integer"]})))))

(deftest all-of-is-merged
  (let [s (codec/sanitize-schema
           {:type  "object"
            :allOf [{:properties {"a" {:type "string" :contentMediaType "text/plain"}}
                     :required   ["a"]}
                    {:properties {"b" {:type "integer"}}
                     :required   ["b"]}]})]
    (is (accepted? s))
    (is (= #{"a" "b"} (set (keys (:properties s)))))
    (is (= ["a" "b"] (:required s)))))

(deftest one-of-reads-as-any-of
  (is (= {:anyOf [{:type "string"} {:type "number"}]}
         (codec/sanitize-schema {:oneOf [{:type "string"} {:type "number"}]})))
  (testing "a null alternative reads as nullable and a lone alternative folds in"
    (is (= {:type "string" :nullable true}
           (codec/sanitize-schema {:anyOf [{:type "string"} {:type "null"}]})))))

(deftest const-and-enum-are-string-enums
  (is (= {:type "string" :enum ["on"]} (codec/sanitize-schema {:const "on"})))
  (is (= {:type "string" :enum ["1" "2"]}
         (codec/sanitize-schema {:type "integer" :enum [1 2]}))))

(deftest required-names-only-declared-properties
  (is (= ["a"]
         (:required (codec/sanitize-schema
                     {:type       "object"
                      :properties {:a {:type "string"}}
                      :required   ["a" "ghost"]})))))

(deftest an-untyped-schema-gets-a-type
  (is (= "object" (:type (codec/sanitize-schema {:properties {"a" {}}}))))
  (is (= {:type "string"} (get-in (codec/sanitize-schema {:properties {"a" {}}})
                                  [:properties "a"])))
  (is (= {:type "array" :items {:type "string"}}
         (codec/sanitize-schema {:type "array"})))
  (is (= {:type "string"} (codec/sanitize-schema true))))

(deftest an-unsupported-format-is-dropped
  (is (= {:type "string"} (codec/sanitize-schema {:type "string" :format "uri"})))
  (is (= {:type "string" :format "date-time"}
         (codec/sanitize-schema {:type "string" :format "date-time"})))
  (is (= {:type "integer" :format "int64"}
         (codec/sanitize-schema {:type "integer" :format "int64"}))))

(deftest a-declaration-carries-only-accepted-parameters
  (let [tool  {:type     "function"
               :function {:name        "probe"
                          :description "d"
                          :parameters
                          {"type"                 "object"
                           "additionalProperties" false
                           "properties"
                           {"path"  {"type" ["string" "null"] "description" "p"}
                            "image" {"allOf" [{"contentMediaType" "image/png"}]
                                     "type"  "string"}
                            "mode"  {"oneOf" [{"const" "a"} {"const" "b"}]}
                            "items" {"type"  "array"
                                     "items" {"type"       "object"
                                              "properties" {"n" {"type" "integer" "format" "uint8"}}}}}
                           "required"             ["path"]}}}
        decl  (-> (codec/tools->gemini [tool]) first :functionDeclarations first)
        seen  (atom #{})]
    (is (accepted? (:parameters decl)))
    (is (= ["path"] (get-in decl [:parameters :required])))
    (walk/postwalk (fn [x] (when (map-entry? x) (swap! seen conj (key x))) x)
                   (:parameters decl))
    (is (empty? (filter #{:contentMediaType "contentMediaType" :allOf :oneOf :const
                          :additionalProperties "additionalProperties"}
                        @seen)))))

(deftest a-tool-with-no-property-declares-no-parameters
  (doseq [params [nil {} {:type "object"} {:type "object" :properties {}}]]
    (let [decl (-> (codec/tools->gemini [{:function {:name "ping" :parameters params}}])
                   first :functionDeclarations first)]
      (is (= {:name "ping" :description ""} decl)))))
