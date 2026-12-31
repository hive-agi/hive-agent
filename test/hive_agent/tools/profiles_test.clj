(ns hive-agent.tools.profiles-test
  (:require [clojure.test :refer [deftest testing is are use-fixtures]]
            [clojure.set :as set]
            [hive-agent.tools.profiles :as profiles]
            [hive-agent.tools.definitions :as defs]
            [hive-agent.tools.test-catalog :as stub]))

;; Profiles resolve against the ADVERTISED surface, which is projected from the
;; host. A bare test JVM has no booted server, so these tests inject a host that
;; offers exactly what the profiles ask for and assert the resolution logic
;; against it.
(use-fixtures :each stub/with-profile-surface)

(deftest every-preset-resolves-to-non-empty-set
  (testing "Every preset resolves to a non-empty tool set"
    (doseq [preset (profiles/available-presets)]
      (let [tools (profiles/preset-tool-names preset)]
        (is (pos? (count tools))
            (str "Preset " preset " should have at least one tool"))))))

(deftest default-preset-includes-all-known-tools
  (testing ":default preset includes ALL known tool names"
    (let [default-tools (profiles/preset-tool-names :default)
          all-tools     (defs/tool-names)]
      (is (= all-tools default-tools)
          (str "Missing from :default: " (set/difference all-tools default-tools)
               " Extra in :default: " (set/difference default-tools all-tools))))))

(deftest profile-composition-is-associative
  (testing "Union of profile sets is order-independent"
    (let [ab (into (profiles/profile-tools :base) (profiles/profile-tools :analysis))
          ba (into (profiles/profile-tools :analysis) (profiles/profile-tools :base))]
      (is (= ab ba)))))

(deftest every-tool-in-profiles-exists-in-definitions
  (testing "Every tool name in profiles exists in defs/tool-names"
    (let [all-profile-tools (reduce into #{} (vals profiles/profiles))
          known-tools       (defs/tool-names)]
      (is (set/subset? all-profile-tools known-tools)
          (str "Unknown tools in profiles: "
               (set/difference all-profile-tools known-tools))))))

(deftest resolve-tool-schemas-returns-filtered-schemas
  (testing "resolve-tool-schemas returns only schemas in the preset's tool set"
    (doseq [preset (profiles/available-presets)]
      (let [allowed (profiles/preset-tool-names preset)
            schemas (profiles/resolve-tool-schemas preset)]
        (doseq [schema schemas]
          (is (contains? allowed (get-in schema [:function :name]))
              (str "Schema " (get-in schema [:function :name])
                   " not in preset " preset)))
        ;; Count should match
        (is (= (count allowed) (count schemas))
            (str "Schema count mismatch for " preset
                 ": expected " (count allowed) " got " (count schemas)))))))

(deftest unknown-preset-falls-back-to-default
  (testing "Unknown preset key falls back to :default"
    (is (= (profiles/preset-tool-names :default)
           (profiles/preset-tool-names :nonexistent-preset)))))

(deftest explorer-has-no-editing-or-coordination
  (testing ":explorer preset has base + analysis only"
    (let [tools (profiles/preset-tool-names :explorer)]
      (is (contains? tools "read_file"))
      (is (contains? tools "analysis"))
      (is (not (contains? tools "file_write")))
      (is (not (contains? tools "hivemind"))))))

(deftest code-reviewer-has-no-editing
  (testing ":code-reviewer has no editing tools"
    (let [tools (profiles/preset-tool-names :code-reviewer)]
      (is (not (contains? tools "file_write")))
      (is (not (contains? tools "magit")))
      (is (contains? tools "analysis"))
      (is (contains? tools "memory")))))
