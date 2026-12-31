(ns hive-agent.todo.derive-test
  "Trifecta (golden + property + mutation) for `derive/derive-todos`, the pure
   projection of tool-call outcomes into a continuity TODO list, and the
   recorder that writes it for a model that never calls todo_write.

   The contract pinned here: a call that worked is a :completed item, a call
   that failed is an :in_progress item carrying its error, one item per call
   label (a later outcome replaces an earlier one), the list is bounded, it
   always holds an :in_progress item, and once the model calls todo_write the
   derived list stands down."
  (:require [basic-tools-mcp.todo-core :as todo]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.todo.derive :as derive]
            [hive-agent.todo.recorder :as recorder]))

;; =============================================================================
;; Turn builders
;; =============================================================================

(defn- call
  ([id tool args] {:id id :function {:name tool :arguments args}}))

(defn- result [id content] {:role "tool" :tool_call_id id :content content})

(defn- turn
  "One turn of [tool args content] calls, as [tool-calls tool-results]."
  [& calls]
  (let [ids (map #(str "c" %) (range))]
    [(mapv (fn [id [tool args _]] (call id tool args)) ids calls)
     (mapv (fn [id [_ _ content]] (result id content)) ids calls)]))

(def ^:private ls-ok   (turn ["bash" "{\"command\":\"ls\"}" "a.clj"]))
(def ^:private ls-fail (turn ["bash" "{\"command\":\"ls\"}" "Error: timed out"]))
(def ^:private edit-fail (turn ["edit" "{\"file_path\":\"a.clj\"}" "Error: no match"]))
(def ^:private edit-ok   (turn ["edit" "{\"file_path\":\"a.clj\"}" "edited"]))
(def ^:private model-todo (turn ["todo_write" "{\"todos\":[]}" "Todos updated"]))
(def ^:private control (turn ["request_turns" "{}" "granted"]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-call
  (gen/tuple (gen/elements ["bash" "edit" "read_file"])
             (gen/elements ["{\"command\":\"ls\"}" "{\"file_path\":\"a\"}" "{\"path\":\"b\"}"])
             (gen/elements ["Error: boom" "Error: gone" "fine" "done"])))

(def gen-turn (gen/fmap #(apply turn %) (gen/vector gen-call 1 3)))

(def gen-turns (gen/vector gen-turn 0 20))

;; =============================================================================
;; Reference model and mutants
;; =============================================================================

(defn- fold-with
  "derive-todos with `step-fn` in place of `derive/step`."
  [step-fn]
  (fn [turns]
    (derive/todos (reduce (fn [s [c rs]] (step-fn s c rs)) derive/empty-state turns))))

(def ^:private never-bounded
  "Mutant: the cap is ignored."
  (fold-with (fn [s c rs] (derive/step s c rs 1000))))

(def ^:private no-dedupe
  "Mutant: every outcome is a new item, even for the same call label."
  (fold-with (fn [s c rs]
               (update s :entries into
                       (map (fn [o] (assoc (derive/outcome-entry o) :key (gensym)))
                            (derive/outcomes c rs))))))

(def ^:private failure-completes
  "Mutant: a failed call reads as completed."
  (fold-with (fn [s c rs]
               (derive/step s c
                            (mapv #(assoc % :content "fine") rs)))))

(def ^:private ignores-model
  "Mutant: the derived list overwrites the model's own."
  (fold-with (fn [s c rs]
               (derive/step s (remove #(= "todo_write" (:name (:function %))) c) rs))))

(defn- sound?
  "Invariants of any derived list: nil, or bounded, valid items, with an
   :in_progress item."
  [items]
  (or (nil? items)
      (and (<= (count items) (inc derive/default-max-items))
           (every? #(and (string? (:content %)) (string? (:activeForm %))
                         (#{:in_progress :completed} (:status %)))
                   items)
           (some #(= :in_progress (:status %)) items))))

(def ^:private over-cap
  "Twelve distinct successes then a failure: more than the cap holds."
  (conj (mapv (fn [i] (turn ["bash" (str "{\"command\":\"c" i "\"}") "ok"])) (range 12))
        edit-fail))

(deftrifecta derive-todos
  hive-agent.todo.derive/derive-todos
  {:golden-path "test/golden/todo/derive-todos.edn"
   :cases       {:no-turns        []
                 :one-success     [ls-ok]
                 :one-failure     [ls-fail]
                 :failure-retried [ls-fail ls-ok]
                 :success-then-failure [ls-ok ls-fail]
                 :two-tools       [ls-ok edit-fail]
                 :repeat-dedupes  [ls-ok ls-ok ls-ok]
                 :model-takes-over [ls-ok edit-fail model-todo ls-ok]
                 :control-ignored [control]
                 :edit-recovers   [edit-fail edit-ok]
                 :over-the-cap    over-cap}
   :xf          identity
   :gen         gen-turns
   :pred        sound?
   :num-tests   200
   :mutations   [["cap ignored"           never-bounded]
                 ["no dedupe"             no-dedupe]
                 ["failure reads done"    failure-completes]
                 ["model not respected"   ignores-model]]})

;; =============================================================================
;; Properties and examples beyond the trifecta
;; =============================================================================

(defspec derived-list-is-always-sound 200
  (prop/for-all [turns gen-turns]
    (sound? (derive/derive-todos turns))))

(defspec derived-list-is-a-valid-todo-write 200
  (prop/for-all [turns gen-turns]
    (let [items (derive/derive-todos turns)]
      (or (nil? items)
          (r/ok? (todo/write-todos! (todo/make-in-memory-store) "a" items))))))

(defspec labels-are-unique-in-the-entries 200
  (prop/for-all [turns gen-turns]
    (let [s (reduce (fn [s [c rs]] (derive/step s c rs)) derive/empty-state turns)
          ks (map :key (:entries s))]
      (= (count ks) (count (set ks))))))

(deftest success-and-failure-project-to-status
  (testing "a worked call is completed, with a continue item keeping the list alive"
    (is (= [{:content "Ran bash: ls" :status :completed :activeForm "Running bash: ls"}
            derive/continue-item]
           (derive/derive-todos [ls-ok]))))
  (testing "a failed call is in progress and carries its error"
    (is (= [{:content "Resolve failed bash: ls - Error: timed out"
             :status :in_progress
             :activeForm "Resolving failed bash: ls"}]
           (derive/derive-todos [ls-fail]))))
  (testing "a retry that works replaces the failure"
    (is (= :completed (:status (first (derive/derive-todos [ls-fail ls-ok]))))))
  (testing "nothing ran, nothing derived"
    (is (nil? (derive/derive-todos [])))
    (is (nil? (derive/derive-todos [control])))))

(deftest the-model-wins
  (testing "a todo_write call ends the derivation for the run"
    (is (nil? (derive/derive-todos [ls-ok model-todo])))
    (is (nil? (derive/derive-todos [model-todo ls-ok edit-fail])))))

(deftest unpaired-and-string-keyed-messages-are-tolerated
  (testing "a call without a result leaves no entry"
    (is (nil? (derive/derive-todos [[[(call "x" "bash" "{}")] []]]))))
  (testing "string-keyed messages (JSON replay) read the same"
    (let [t [[{"id" "c0" "function" {"name" "bash" "arguments" "{\"command\":\"ls\"}"}}]
             [{"role" "tool" "tool_call_id" "c0" "content" "a.clj"}]]]
      (is (= (derive/derive-todos [ls-ok]) (derive/derive-todos [t])))))
  (testing "unparseable arguments label by tool name alone"
    (is (= "Ran bash"
           (:content (first (derive/derive-todos
                             [(turn ["bash" "not json" "ok"])])))))))

(deftest the-list-is-bounded-oldest-completed-first
  (let [many (mapv (fn [i] (turn ["bash" (str "{\"command\":\"c" i "\"}") "ok"])) (range 30))
        items (derive/derive-todos (conj many edit-fail))]
    (is (<= (count items) derive/default-max-items))
    (is (some #(= :in_progress (:status %)) items) "the live failure survives the cap")
    (is (not-any? #(= "Ran bash: c0" (:content %)) items) "the oldest completed went first")))

;; =============================================================================
;; Recorder: the executor decorator over an in-memory store (a port, no redefs)
;; =============================================================================

(defn- scripted-executor
  "An executor answering each batch with the next scripted result vector."
  [script]
  (let [left (atom script)]
    (fn [_calls] (let [x (first @left)] (swap! left rest) x))))

(deftest a-weak-model-that-never-calls-todo-write-gets-a-skeleton
  (let [store (todo/make-in-memory-store)
        [c1 r1] ls-fail
        [c2 r2] ls-ok
        exec (recorder/wrap-executor (scripted-executor [r1 r2]) "ag-1" {:store store})]
    (testing "results pass through untouched"
      (is (= r1 (exec c1))))
    (testing "the failure is in the store as in-progress"
      (is (= [:in_progress] (mapv :status (todo/get-todos store "ag-1")))))
    (testing "the retry that worked completes it, and the list stays alive"
      (is (= r2 (exec c2)))
      (is (= [:completed :in_progress] (mapv :status (todo/get-todos store "ag-1")))))))

(deftest the-model-owns-the-list-once-it-writes-one
  (let [store (todo/make-in-memory-store)
        [c0 r0] model-todo
        [c1 r1] edit-fail
        _ (todo/write-todos! store "ag-1" [{:content "mine" :status :pending :activeForm "Doing mine"}])
        exec (recorder/wrap-executor (scripted-executor [r0 r1]) "ag-1" {:store store})]
    (exec c0)
    (exec c1)
    (is (= ["mine"] (mapv :content (todo/get-todos store "ag-1"))))))

(deftest a-failing-store-never-fails-the-tool-call
  (let [boom (reify todo/ITodoStore
               (-store-id [_] :boom)
               (-read-todos [_ _] (r/ok []))
               (-write-todos! [_ _ _] (throw (ex-info "store down" {})))
               (-clear-todos! [_ _] (r/ok {:cleared []}))
               (-list-agents [_] (r/ok [])))
        [c r] ls-fail
        exec (recorder/wrap-executor (scripted-executor [r]) "ag-1" {:store boom})]
    (is (= r (exec c)))))

(deftest an-unchanged-list-is-not-rewritten
  (let [writes (atom 0)
        inner (todo/make-in-memory-store)
        counting (reify todo/ITodoStore
                   (-store-id [_] :counting)
                   (-read-todos [_ a] (todo/-read-todos inner a))
                   (-write-todos! [_ a items] (swap! writes inc) (todo/-write-todos! inner a items))
                   (-clear-todos! [_ a] (todo/-clear-todos! inner a))
                   (-list-agents [_] (todo/-list-agents inner)))
        [c r] ls-fail
        exec (recorder/wrap-executor (scripted-executor [r r r]) "ag-1" {:store counting})]
    (exec c) (exec c) (exec c)
    (is (= 1 @writes))))

(deftest the-fallback-is-opt-in
  (is (false? (recorder/enabled? nil nil)) "off by default")
  (is (true? (recorder/enabled? nil "true")))
  (is (true? (recorder/enabled? nil "1")))
  (is (false? (recorder/enabled? nil "0")))
  (is (false? (recorder/enabled? nil "garbage")))
  (is (true? (recorder/enabled? true nil)) "the spawn's flag wins")
  (is (false? (recorder/enabled? false "true")) "an explicit false wins too")
  (let [exec (fn [_] [])]
    (is (identical? exec (recorder/maybe-wrap-executor exec {:todo-derive false :agent-id "a"})))
    (is (not (identical? exec (recorder/maybe-wrap-executor exec {:todo-derive true :agent-id "a"}))))
    (is (nil? (recorder/maybe-wrap-executor nil {:todo-derive true})) "no executor stays none")))
