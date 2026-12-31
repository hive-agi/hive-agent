(ns hive-agent.loop.bb-agentic-task-label-test
  "Shouts carry a short task label, never the whole task: a wave of lings with
   multi-kilobyte briefs would otherwise piggyback every brief onto the
   coordinator on every turn."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.bb-agentic :as bba]))

(def ^:private brief
  (str "\n\n  # Implement live.math/clamp\n\n"
       (apply str (repeat 400 "## Workspace rules and a long definition of done.\n"))))

(deftest the-label-is-the-first-non-blank-line
  (is (= "# Implement live.math/clamp" (bba/task-label brief)))
  (is (= "" (bba/task-label nil)))
  (is (= "" (bba/task-label "\n  \n"))))

(defspec a-label-is-bounded-and-is-a-prefix-of-its-first-line 300
  (prop/for-all [lines (gen/vector gen/string-ascii 0 6)]
    (let [task  (str/join "\n" lines)
          label (bba/task-label task)
          first-line (str/trim (or (first (remove str/blank? (str/split-lines task))) ""))]
      (and (<= (count label) (inc bba/task-label-max))
           (not (str/includes? label "\n"))
           (if (<= (count first-line) bba/task-label-max)
             (= label first-line)
             (and (str/ends-with? label "…")
                  (str/starts-with? first-line (subs label 0 bba/task-label-max))))))))

(deftest spawn-and-exit-shouts-carry-the-label-not-the-brief
  (let [shouts (atom [])
        port   (fn [agent-id event data] (swap! shouts conj [agent-id event data]))]
    (do
      (#'bba/emit-started! port "ling-1" "hive-mcp" brief 50 {})
      (#'bba/emit-exit! port "ling-1"
                        {:outcome-variant :outcome/completed :turns 3 :tool-calls-made 2}
                        brief {} {}))
    (is (= 2 (count @shouts)))
    (doseq [[_ _ data] @shouts]
      (is (< (count (pr-str data)) 400) "a shout stays small whatever the brief size")
      (is (= (bba/task-label brief) (:task data))))))

(deftest per-turn-shouts-carry-the-label-not-the-brief
  (let [shouts  (atom [])
        llm-fn  (fn [_ctx _state] {:content "done"})
        wrapped (#'bba/wrap-llm-fn llm-fn (atom {:turns 0 :transcript []}) (atom false)
                                   "ling-1" brief {:verbose? true
                                                    :shout-fn (fn [_ _ data] (swap! shouts conj data))})]
    (do
      (wrapped {} {:turn 0}))
    (testing "the progress shout and the verbose exchange shout both carry only the label"
      (is (= 2 (count @shouts)))
      (is (every? #(= (bba/task-label brief) (:task %)) @shouts)))))
