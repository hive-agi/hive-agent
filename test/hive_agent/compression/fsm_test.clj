(ns hive-agent.compression.fsm-test
  "Tests for KG-Compression FSM and full agent loop integration."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.kg.store :as store]
            [hive-agent.compression.fsm :as fsm]
            [hive-agent.loop.core :as loop]
            [hive-agent.llm.openrouter :as llm]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.context.core :as context]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- make-tool-call [id name args]
  {:id id :type "function" :function {:name name :arguments (json/write-str args)}})

(defn- make-tool-result [id content]
  {:role "tool" :tool_call_id id :content content})

;; =============================================================================
;; FSM Compression Unit Tests
;; =============================================================================

(deftest compress-turn-basic-test
  (testing "compress-turn produces messages from a tool-call turn"
    (let [kg     (store/create-store)
          resp   {:content    "Let me read the file."
                  :tool_calls [(make-tool-call "c1" "read_file" {:path "/tmp/test.clj"})]}
          results [(make-tool-result "c1" "(ns test)\n(defn foo [] 42)")]
          output  (fsm/compress-turn kg 1 resp results
                                     {:task "Fix the bug" :token-budget 4000})]
      ;; Should produce messages
      (is (vector? (:messages output)))
      (is (>= (count (:messages output)) 1))
      ;; Should have stored nodes
      (is (pos? (count (:stored-ids output))))
      ;; Should report node count
      (is (pos? (:node-count output))))))

(deftest compress-turn-multi-tool-test
  (testing "Compression handles multiple tool calls per turn"
    (let [kg     (store/create-store)
          resp   {:content    "Searching and reading..."
                  :tool_calls [(make-tool-call "c1" "read_file" {:path "/a.clj"})
                               (make-tool-call "c2" "grep" {:pattern "defn"})
                               (make-tool-call "c3" "bash" {:command "ls"})]}
          results [(make-tool-result "c1" "(ns a)")
                   (make-tool-result "c2" "a.clj:1: defn foo")
                   (make-tool-result "c3" "a.clj\nb.clj")]
          output  (fsm/compress-turn kg 1 resp results
                                     {:task "Explore" :token-budget 4000})]
      ;; 3 tool nodes + 1 reasoning = 4 stored
      (is (= 4 (count (:stored-ids output))))
      (is (= 4 (:node-count output))))))

(deftest compress-turn-accumulates-test
  (testing "Multiple turns accumulate in KG store"
    (let [kg (store/create-store)]
      ;; Turn 1
      (fsm/compress-turn kg 1
                         {:content "Reading..." :tool_calls [(make-tool-call "c1" "read_file" {:path "/a.clj"})]}
                         [(make-tool-result "c1" "(ns a)")]
                         {:task "Work" :token-budget 4000})
      ;; Turn 2
      (fsm/compress-turn kg 2
                         {:content "Searching..." :tool_calls [(make-tool-call "c2" "grep" {:pattern "bug"})]}
                         [(make-tool-result "c2" "found 3 bugs")]
                         {:task "Work" :token-budget 4000})
      ;; Turn 3
      (let [output (fsm/compress-turn kg 3
                                      {:content "Fixed it." :tool_calls [(make-tool-call "c3" "file_write" {:file_path "/a.clj" :content "(ns a-fixed)"})]}
                                      [(make-tool-result "c3" "OK")]
                                      {:task "Work" :token-budget 4000})]
        ;; Should have accumulated all nodes
        (is (>= (:node-count output) 6))
        ;; Compressed turns should be tracked
        (let [stats (store/store-stats kg)]
          (is (= 3 (:turns-compressed stats))))))))

(deftest compress-turn-with-compression-stats-test
  (testing "Reports compression ratio when raw-messages provided"
    (let [kg  (store/create-store)
          ;; Simulate a big raw message history
          raw [{:role "system" :content (apply str (repeat 500 "x"))}
               {:role "user" :content "do task"}
               {:role "assistant" :content (apply str (repeat 300 "y"))}
               {:role "tool" :content (apply str (repeat 1000 "z"))}]
          resp {:content "I analyzed it."
                :tool_calls [(make-tool-call "c1" "read_file" {:path "/big.txt"})]}
          results [(make-tool-result "c1" (apply str (repeat 500 "data ")))]
          output (fsm/compress-turn kg 1 resp results
                                    {:task "compress test"
                                     :token-budget 2000
                                     :raw-messages raw})]
      (is (some? (:compression output)))
      (is (pos? (get-in output [:compression :raw-tokens])))
      (is (pos? (get-in output [:compression :compressed-tokens]))))))

;; =============================================================================
;; Full Agent Loop Integration Tests (with KG-Compression)
;; =============================================================================

(defn- mock-chat-completion
  "Create a mock chat-completion fn from a response sequence."
  [responses]
  (let [remaining (atom (vec responses))]
    (fn [_params]
      (let [resp (first @remaining)]
        (swap! remaining #(vec (rest %)))
        (or resp {:role "assistant" :content "(no more mock responses)" :usage {}})))))

(defn- mock-execute-tool-calls
  "Create a mock execute-tool-calls fn (ctx-aware signature)."
  [result-fn]
  (fn [_ctx tool-calls]
    (mapv (fn [tc]
            {:role         "tool"
             :tool_call_id (:id tc)
             :content      (result-fn tc)})
          tool-calls)))

(defmacro with-mocks
  [{:keys [llm-responses tool-result-fn]} & body]
  `(let [tool-fn# (or ~tool-result-fn (fn [_tc#] "mock-tool-result"))]
     (with-redefs [llm/chat-completion      (mock-chat-completion ~llm-responses)
                   bridge/execute-tool-calls (mock-execute-tool-calls tool-fn#)]
       ~@body)))

(deftest run-agent-kg-compress-simple-test
  (testing "KG-compressed agent returns result with kg-stats"
    (with-mocks {:llm-responses [{:role "assistant" :content "Done." :usage {}}]}
      (let [result (loop/run-agent {:task "Simple task"
                                    :max-turns 5
                                    :kg-compress? true})]
        (is (= "Done." (:result result)))
        (is (= 1 (:turns result)))
        (is (some? (:kg-stats result)))))))

(deftest run-agent-kg-compress-multi-turn-test
  (testing "KG-compressed multi-turn loop works correctly"
    (with-mocks {:llm-responses
                 [;; Turn 1: tool call
                  {:role       "assistant"
                   :content    "Let me read the file."
                   :tool_calls [{:id "c1" :type "function"
                                 :function {:name "read_file"
                                            :arguments (json/write-str {:path "/test.clj"})}}]
                   :usage {}}
                  ;; Turn 2: another tool call
                  {:role       "assistant"
                   :content    "Now searching..."
                   :tool_calls [{:id "c2" :type "function"
                                 :function {:name "grep"
                                            :arguments (json/write-str {:pattern "bug"})}}]
                   :usage {}}
                  ;; Turn 3: final response
                  {:role "assistant" :content "Found and fixed the bug." :usage {}}]
                 :tool-result-fn (fn [tc] (str "result-for-" (:id tc)))}
      (let [result (loop/run-agent {:task "Find the bug"
                                    :max-turns 10
                                    :kg-compress? true
                                    :token-budget 4000})]
        (is (= "Found and fixed the bug." (:result result)))
        (is (= 3 (:turns result)))
        (is (= 2 (:tool-calls-made result)))
        ;; KG stats should show stored nodes
        (is (some? (:kg-stats result)))
        (is (pos? (get-in result [:kg-stats :total-nodes])))
        (is (= 2 (get-in result [:kg-stats :turns-compressed])))))))

(deftest run-agent-kg-compress-constant-context-test
  (testing "Context size stays bounded with KG-compression"
    (let [messages-sizes (atom [])]
      (with-redefs [llm/chat-completion
                    (let [call-count (atom 0)]
                      (fn [params]
                        (swap! call-count inc)
                        ;; Record how many tokens are in the messages
                        (let [total-tokens (->> (:messages params)
                                                (map :content)
                                                (map str)
                                                (map context/estimate-tokens)
                                                (reduce +))]
                          (swap! messages-sizes conj total-tokens))
                        (if (<= @call-count 8)
                          ;; Return tool calls for 8 turns
                          {:role "assistant" :content (str "Turn " @call-count " analysis.")
                           :tool_calls [{:id (str "c" @call-count) :type "function"
                                         :function {:name "read_file"
                                                    :arguments (json/write-str {:path (str "/file" @call-count ".clj")})}}]
                           :usage {}}
                          ;; Final response
                          {:role "assistant" :content "All done." :usage {}})))
                    bridge/execute-tool-calls
                    (fn [_ctx tool-calls]
                      (mapv (fn [tc]
                              {:role "tool"
                               :tool_call_id (:id tc)
                               :content (str "(ns file" (:id tc) ")\n"
                                             (apply str (repeat 100 "code ")))})
                            tool-calls))]
        (let [result (loop/run-agent {:task "Read many files"
                                      :max-turns 15
                                      :kg-compress? true
                                      :token-budget 3000})]
          (is (= "All done." (:result result)))
          (is (= 9 (:turns result)))
          ;; Key assertion: context size should NOT grow linearly
          ;; With raw accumulation, each turn adds ~100+ tokens of tool results
          ;; With KG-compression, context should stabilize after a few turns
          (let [sizes @messages-sizes]
            ;; After compression kicks in (turn 2+), sizes should plateau
            ;; The last 3 sizes should be within 2x of each other (not growing)
            (when (>= (count sizes) 4)
              (let [late-sizes (take-last 3 sizes)
                    min-late   (apply min late-sizes)
                    max-late   (apply max late-sizes)]
                (is (< max-late (* min-late 2))
                    (str "Context not stabilizing: late sizes=" late-sizes))))
            ;; Also: last size should be bounded by budget (3000 tokens)
            ;; Allow some overhead for user message
            (is (< (last sizes) 4000)
                (str "Context exceeds budget: " (last sizes) " tokens"))))))))

(deftest run-agent-backward-compat-test
  (testing "kg-compress? false preserves v0.2.0 behavior"
    (let [messages-sizes (atom [])]
      (with-redefs [llm/chat-completion
                    (let [call-count (atom 0)]
                      (fn [params]
                        (swap! call-count inc)
                        (swap! messages-sizes conj (count (:messages params)))
                        (if (= 1 @call-count)
                          {:role "assistant" :content ""
                           :tool_calls [{:id "c1" :type "function"
                                         :function {:name "bash" :arguments "{}"}}]
                           :usage {}}
                          {:role "assistant" :content "Done" :usage {}})))
                    bridge/execute-tool-calls
                    (fn [_ctx tool-calls]
                      (mapv (fn [tc] {:role "tool" :tool_call_id (:id tc) :content "ok"})
                            tool-calls))]
        (let [result (loop/run-agent {:task "Compat test"
                                      :max-turns 5
                                      :kg-compress? false})]
          (is (= "Done" (:result result)))
          ;; Messages should grow (v0.2.0 behavior)
          (is (< (first @messages-sizes) (second @messages-sizes)))
          ;; No kg-stats in result
          (is (nil? (:kg-stats result))))))))

;; =============================================================================
;; Store Handler Unit Tests (refactored helpers)
;; =============================================================================

(deftest store-handler-stores-nodes-test
  (testing "Stores all extracted nodes and returns their IDs"
    (let [kg (store/create-store)
          resources {:kg-store kg}
          data {:extracted-nodes [{:type :file-state :content "File: /a.clj" :turn 1 :meta {:path "/a.clj"}}
                                  {:type :reasoning :content "Analyzing code" :turn 1 :meta {:source :assistant}}
                                  {:type :command-result :content "$ ls\na.clj" :turn 1 :meta {:tool "bash"}}]
                :turn 1}
          result (fsm/store-handler resources data)]
      (is (= 3 (count (:stored-ids result))))
      (is (every? string? (:stored-ids result)))
      (is (= 3 (:total-nodes (store/store-stats kg)))))))

(deftest store-handler-creates-supersedes-edges-test
  (testing "Creates :supersedes edge when file-state already exists for path"
    (let [kg (store/create-store)
          ;; Pre-populate with an existing file-state for /tmp/foo.clj
          old-id (store/add-node! kg :file-state "v1 of foo" 1 {:path "/tmp/foo.clj"})
          resources {:kg-store kg}
          data {:extracted-nodes [{:type :file-state :content "v2 of foo" :turn 2 :meta {:path "/tmp/foo.clj"}}]
                :turn 2}
          result (fsm/store-handler resources data)
          new-id (first (:stored-ids result))
          edges (store/get-edges-from kg new-id)]
      ;; Should have created a supersedes edge from new to old
      (is (= 1 (count edges)))
      (is (= old-id (:to (first edges))))
      (is (= :supersedes (:relation (first edges)))))))

(deftest store-handler-no-supersedes-for-new-files-test
  (testing "No supersedes edges for never-seen file paths"
    (let [kg (store/create-store)
          resources {:kg-store kg}
          data {:extracted-nodes [{:type :file-state :content "File: /new.clj" :turn 1 :meta {:path "/new.clj"}}]
                :turn 1}
          result (fsm/store-handler resources data)]
      (is (= 1 (count (:stored-ids result))))
      ;; No edges should exist
      (is (= 0 (:total-edges (store/store-stats kg)))))))

(deftest store-handler-marks-turn-compressed-test
  (testing "Increments turns-compressed in store stats"
    (let [kg (store/create-store)
          resources {:kg-store kg}
          data {:extracted-nodes [{:type :reasoning :content "thinking" :turn 1 :meta {}}]
                :turn 1}]
      (is (= 0 (:turns-compressed (store/store-stats kg))))
      (fsm/store-handler resources data)
      (is (= 1 (:turns-compressed (store/store-stats kg))))
      ;; Second call increments again
      (fsm/store-handler resources (assoc data :turn 2))
      (is (= 2 (:turns-compressed (store/store-stats kg)))))))

(deftest store-handler-preserves-data-keys-test
  (testing "Output preserves all input keys plus adds :stored-ids"
    (let [kg (store/create-store)
          resources {:kg-store kg}
          data {:extracted-nodes [{:type :reasoning :content "x" :turn 1 :meta {}}]
                :turn 1
                :response {:content "hello"}
                :tool-results []}
          result (fsm/store-handler resources data)]
      ;; All original keys preserved
      (is (= 1 (:turn result)))
      (is (= {:content "hello"} (:response result)))
      (is (= [] (:tool-results result)))
      ;; :stored-ids added
      (is (vector? (:stored-ids result)))
      (is (= 1 (count (:stored-ids result)))))))
