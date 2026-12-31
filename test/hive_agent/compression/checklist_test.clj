(ns hive-agent.compression.checklist-test
  "The checklist taken from the messages a compaction is about to drop."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.compression.fsm :as fsm]))

(defn- call [id tool args]
  {:id id :type "function" :function {:name tool :arguments (json/write-str args)}})

(defn- turn
  "One exchange: an assistant message calling TOOL, and its result."
  [text tool args result]
  [{:role "assistant" :content text :tool_calls [(call "c1" tool args)]}
   {:role "tool" :tool_call_id "c1" :content result}])

(def ^:private dropped
  (vec (concat
        (turn "Reading the parser." "read_file" {:path "/w/parse.go"}
              "package w\n\nfunc Parse(s string) (int, error) {\n  return 0, nil // error is swallowed\n}\n")
        (turn "The bug is in Sum because it skips the last row." "file_write"
              {:file_path "/w/sum.go" :content "func Sum(xs []int) int {\n  return 1\n}\n"} "OK")
        (turn "" "bash" {:command "go test ./..."}
              "--- FAIL: TestSum\nsum_test.go:9: failed: got 1\nFAIL w 0.01s")
        (turn "Next: handle the empty slice.\n- [ ] update the README" "bash" {:command "ls"} "a\nb"))))

(deftest each-section-is-taken-word-for-word
  (let [c (fsm/checklist dropped)]
    (is (= ["/w/parse.go (read)" "/w/sum.go (changed)"] (:files c)))
    (is (= ["The bug is in Sum because it skips the last row."] (:decisions c)))
    (is (some #(str/includes? % "sum_test.go:9: failed: got 1") (:errors c)))
    (is (= ["func Parse(s string) (int, error)" "func Sum(xs []int) int"] (:signatures c)))
    (is (= ["go test ./... => FAIL w 0.01s"] (:tests c)))
    (is (= ["Next: handle the empty slice." "- [ ] update the README"] (:open-tasks c)))))

(deftest source-code-that-talks-about-errors-is-not-an-error
  (is (not-any? #(str/includes? % "swallowed") (:errors (fsm/checklist dropped)))))

(deftest a-green-summary-is-not-an-error
  (let [run (fn [out] (:errors (fsm/checklist (turn "" "bash" {:command "x"} out))))]
    (is (empty? (run "Ran 3 tests.\n0 failures, 0 errors.")))
    (is (= ["0 failures, 2 errors."] (run "0 failures, 2 errors.")))))

(deftest reused-tool-call-ids-are-read-within-their-own-exchange
  (testing "some providers restart ids every turn"
    (is (= ["go test ./a => ok a 0.1s" "go test ./b => FAIL b 0.1s"]
           (:tests (fsm/checklist (into (turn "" "bash" {:command "go test ./a"} "ok a 0.1s")
                                        (turn "" "bash" {:command "go test ./b"} "FAIL b 0.1s"))))))))

(deftest the-latest-run-of-a-test-command-wins
  (is (= ["go test ./a => ok a 0.1s"]
         (:tests (fsm/checklist (into (turn "" "bash" {:command "go test ./a"} "FAIL a 0.1s")
                                      (turn "" "bash" {:command "go test ./a"} "ok a 0.1s")))))))

(deftest a-section-is-bounded-and-keeps-the-newest
  (let [many  (mapcat #(turn "" "read_file" {:path (str "/w/" % ".go")} "x") (range 100))
        files (:files (fsm/checklist many))]
    (is (= fsm/checklist-items (count files)))
    (is (= "/w/99.go (read)" (last files))))
  (let [long-line (str "failed " (apply str (repeat 5000 "x")))]
    (is (every? #(<= (count %) (+ 3 fsm/checklist-item-chars))
                (:errors (fsm/checklist (turn "" "bash" {:command "x"} long-line)))))))

(deftest odd-messages-do-not-throw
  (is (map? (fsm/checklist [])))
  (is (map? (fsm/checklist [{:role "assistant" :content nil
                             :tool_calls [{:id "a" :function {:name "bash" :arguments "{broken"}}]}
                            {:role "tool" :tool_call_id "zz" :content nil}
                            {:role "user" :content [{:type "text" :text "hi"}]}]))))

;; ---------------------------------------------------------------------------
;; the note
;; ---------------------------------------------------------------------------

(deftest the-note-opens-with-its-marker-and-names-its-sections
  (let [note (fsm/checklist-note 12 dropped [])]
    (is (= "user" (:role note)))
    (is (fsm/compaction-note? note))
    (is (str/includes? (:content note) "turn 12"))
    (doseq [{:keys [title]} fsm/checklist-sections]
      (is (str/includes? (:content note) (str "## " title))))))

(deftest a-later-note-does-not-repeat-an-earlier-one
  (let [one (fsm/checklist-note 5 dropped [])
        two (fsm/checklist-note 9 (into dropped (turn "" "read_file" {:path "/w/new.go"} "x")) [one])]
    (is (str/includes? (:content two) "/w/new.go"))
    (is (not (str/includes? (:content two) "/w/parse.go")))
    (testing "except a test verdict: the last word on a command must be the latest"
      (is (str/includes? (:content two) "go test ./... => FAIL")))))

(deftest a-note-fits-its-budget-and-keeps-every-section
  (let [many (into dropped (mapcat #(turn "" "read_file" {:path (str "/w/" % ".go")} "x") (range 100)))
        full (fsm/checklist-note 5 many [])
        fit  (fsm/checklist-note 5 many [] 150)]
    (is (not (fsm/fits? full 150)))
    (is (fsm/fits? fit 150))
    (is (str/includes? (:content fit) "/w/99.go") "the newest item stays")
    (is (str/includes? (:content fit) "## Open tasks"))
    (is (nil? (fsm/checklist-note 5 many [] 5)))))

(deftest nothing-to-say-is-no-note
  (is (nil? (fsm/checklist-note 3 [{:role "assistant" :content "ok"}] []))))

(deftest only-a-user-message-with-the-marker-is-a-note
  (let [text (:content (fsm/checklist-note 5 dropped []))]
    (is (not (fsm/compaction-note? {:role "tool" :content text})))
    (is (not (fsm/compaction-note? {:role "user" :content (str "see " text)})))
    (is (not (fsm/compaction-note? {:role "user" :content nil})))))

(deftest the-prompt-asks-for-every-section
  (doseq [{:keys [title]} fsm/checklist-sections]
    (is (str/includes? fsm/checklist-prompt title))))
