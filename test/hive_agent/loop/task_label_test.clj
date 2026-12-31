(ns hive-agent.loop.task-label-test
  "A task's label names the WORK: a brief that opens with standing rules is
   not labelled by them."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.task-label :as tl]
            [hive-agent.sixth-sense.detail :as detail]))

(def ^:private wave-brief
  (str "RULE ZERO: never commit or edit in a shared checkout; NEVER git push.\n"
       "IMPORTANT: no AI attribution.\n\n"
       "an earlier bug report: gate duplicate network aliases\n\n"
       "Definition of done ...\n"))

(deftest the-label-skips-standing-rules
  (is (= "an earlier bug report: gate duplicate network aliases" (tl/label wave-brief)))
  (testing "markdown markup around a rule does not hide it"
    (is (= "# Fix the seed mapping"
           (tl/label "> **RULE ZERO**: read-only lane\n- NEVER git push\n# Fix the seed mapping"))))
  (testing "a brief that is only rules keeps its first line"
    (is (= "RULE ZERO: this is a READ-ONLY lane" (tl/label "RULE ZERO: this is a READ-ONLY lane\nNEVER push."))))
  (is (= "" (tl/label nil)))
  (is (= "" (tl/label "\n  \n"))))

(deftest a-title-that-reads-like-a-rule-is-still-the-title
  ;; each has a SECOND line, so a false preamble match would relabel the
  ;; task by it (a one-line brief falls back to its first line and proves
  ;; nothing)
  (doseq [title ["Rules engine: add a retry policy"
                 "Never-started senses flood the log: filter parentless spawns"
                 "Do not regress #12: fix parser crash on empty input"
                 "Note: flaky test in ci_test needs a retry wrapper"
                 "Always-on pulse row for coordinators"
                 "Important fields are missing from the export"
                 "Notebook export never finishes"]]
    (is (= title (tl/label (str title "\nSee the details below\nFiles: src/x.clj"))) title)
    (is (false? (tl/preamble? title)) title))
  (doseq [rule ["RULE ZERO: never commit in a shared checkout"
                "Rule 2: read-only lane"
                "rules: no push"
                "IMPORTANT: no AI attribution"
                "NEVER git push"
                "> **WARNING!** shared checkout"]]
    (is (true? (tl/preamble? rule)) rule)
    (is (= "the work" (tl/label (str rule "\nthe work"))) rule)))

(deftest a-sense-detail-names-the-task-not-its-preamble
  (is (= "an earlier bug report: gate duplicate network aliases"
         (:task (detail/project detail/builtin-fields {:agent-id "l1" :task wave-brief}))))
  (is (nil? (:task (detail/project detail/builtin-fields {:agent-id "l1"})))))

(def ^:private gen-line
  "A brief line: mostly plain text, sometimes a standing rule, sometimes blank."
  (gen/frequency [[5 (gen/fmap #(str "work " % ".") gen/string-alphanumeric)]
                  [3 (gen/elements ["RULE ZERO: never push" "NEVER git push" "IMPORTANT: read-only"
                                    "Rules: none" "  > WARNING! shared checkout"])]
                  [2 (gen/elements ["" "   "])]]))

(defspec a-label-is-the-first-line-that-is-not-a-rule 300
  (prop/for-all [lines (gen/vector gen-line 0 8)
                 n     (gen/choose 1 40)]
    (let [task    (str/join "\n" lines)
          label   (tl/label task n)
          trimmed (remove str/blank? (map str/trim lines))
          ;; the oracle, stated without the function under test
          rule?   (fn [l] (not (str/starts-with? l "work ")))
          subject (or (first (remove rule? trimmed)) (first trimmed) "")]
      (and (<= (count label) (inc n))
           (not (str/includes? label "\n"))
           (if (<= (count subject) n)
             (= label subject)
             (= label (str (subs subject 0 n) "…")))))))
