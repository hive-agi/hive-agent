(ns hive-agent.compression.integration-test
  "Key integration test: 10-turn agent simulation showing compressed context,
   token savings, and compression ratio.

   Run via nREPL:
     (require 'hive-agent.compression.integration-test :reload)
     (clojure.test/run-tests 'hive-agent.compression.integration-test)"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.kg.store :as store]
            [hive-agent.kg.protocols :as proto]
            [hive-agent.compression.fsm :as fsm]
            [hive-agent.context.core :as context]))

;; =============================================================================
;; Simulation Data
;; =============================================================================

(def ^:private simulated-turns
  "10 turns of realistic agent activity."
  [{:turn 1
    :content "Let me read the main file to understand the codebase."
    :tools [{:name "read_file" :args {:path "/src/core.clj"}
             :result "(ns myapp.core\n  (:require [clojure.string :as str]))\n\n(defn process-data [input]\n  (let [cleaned (str/trim input)]\n    (when (seq cleaned)\n      {:status :ok :data cleaned})))"}]}
   {:turn 2
    :content "I see the main function. Let me search for usages."
    :tools [{:name "grep" :args {:pattern "process-data"}
             :result "src/core.clj:4: (defn process-data\nsrc/handler.clj:12: (core/process-data request)\nsrc/test.clj:8: (process-data \"test\")"}]}
   {:turn 3
    :content "Found 3 usages. Let me read the handler to understand the flow."
    :tools [{:name "read_file" :args {:path "/src/handler.clj"}
             :result "(ns myapp.handler\n  (:require [myapp.core :as core]))\n\n(defn handle-request [request]\n  (let [body (:body request)\n        result (core/process-data body)]\n    (if result\n      {:status 200 :body result}\n      {:status 400 :body \"Invalid input\"})))"}]}
   {:turn 4
    :content "I see the bug - no error handling for nil input. Let me fix it."
    :tools [{:name "file_write" :args {:file_path "/src/core.clj" :content "(ns myapp.core...)"}
             :result "OK"}]}
   {:turn 5
    :content "Fix written. Now let me verify with the test file."
    :tools [{:name "read_file" :args {:path "/src/test.clj"}
             :result "(ns myapp.test\n  (:require [clojure.test :refer :all]\n            [myapp.core :as core]))\n\n(deftest process-data-test\n  (is (= {:status :ok :data \"hello\"} (core/process-data \"hello\")))\n  (is (nil? (core/process-data \"\"))))"}
            {:name "bash" :args {:command "clj -X:test"}
             :result "Running tests...\n3 tests, 3 passed, 0 failures."}]}
   {:turn 6
    :content "Tests pass. Let me also check for edge cases in the handler."
    :tools [{:name "grep" :args {:pattern "handle-request"}
             :result "src/handler.clj:4: (defn handle-request\nsrc/routes.clj:8: (handler/handle-request req)"}]}
   {:turn 7
    :content "Let me read the routes file to understand the full request flow."
    :tools [{:name "read_file" :args {:path "/src/routes.clj"}
             :result "(ns myapp.routes\n  (:require [myapp.handler :as handler]))\n\n(def routes\n  [[\"POST\" \"/api/process\" handler/handle-request]\n   [\"GET\" \"/api/health\" (fn [_] {:status 200 :body \"OK\"})]])"}]}
   {:turn 8
    :content "Good, I see the API routes. The fix should handle all paths. Let me update the handler too."
    :tools [{:name "file_write" :args {:file_path "/src/handler.clj" :content "(ns myapp.handler...)"}
             :result "OK"}]}
   {:turn 9
    :content "Handler updated. Running full test suite."
    :tools [{:name "bash" :args {:command "clj -X:test :all"}
             :result "Running all tests...\n8 tests, 8 passed, 0 failures.\nAll tests passed."}]}
   {:turn 10
    :content "All tests pass. The fix handles nil input gracefully across both core and handler."
    :tools []}])

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- make-tool-call [id name args]
  {:id id :type "function" :function {:name name :arguments (json/write-str args)}})

(defn- make-tool-result [id content]
  {:role "tool" :tool_call_id id :content content})

(defn- simulate-turn [kg-store turn-data]
  (let [turn    (:turn turn-data)
        tools   (:tools turn-data)
        tc-data (map-indexed
                 (fn [i tool]
                   {:call   (make-tool-call (str "c" turn "-" i) (:name tool) (:args tool))
                    :result (make-tool-result (str "c" turn "-" i) (:result tool))})
                 tools)
        response {:content    (:content turn-data)
                  :tool_calls (mapv :call tc-data)}
        results  (mapv :result tc-data)]
    (fsm/compress-turn kg-store turn response results
                       {:task "Fix nil input handling bug in process-data"
                        :preset-content "You are an agent fixing bugs in a Clojure web app."
                        :token-budget 4000})))

(defn- estimate-raw-tokens
  "Estimate what raw message accumulation would cost.
   In raw mode, EVERY turn's content + tool results accumulate linearly.
   Also includes the system prompt + user message sent at turn 1."
  [turns-data]
  (let [;; System prompt + user task message overhead (sent once but persists)
        system-overhead (+ (context/estimate-tokens
                            "You are an agent fixing bugs in a Clojure web app.")
                           (context/estimate-tokens
                            "Fix nil input handling bug in process-data"))
        ;; Each turn adds: assistant content + tool call messages + tool result messages
        ;; Tool call messages include function name + args JSON
        per-turn (->> turns-data
                      (mapcat (fn [td]
                                (concat
                                 [(context/estimate-tokens (:content td))]
                                 ;; Tool call overhead (~50 tokens per call for the function spec)
                                 (map (fn [t] (+ 50 (context/estimate-tokens
                                                     (json/write-str (:args t)))))
                                      (:tools td))
                                 ;; Tool results
                                 (map #(context/estimate-tokens (:result %)) (:tools td)))))
                      (reduce +))]
    (+ system-overhead per-turn)))

;; =============================================================================
;; Integration Test
;; =============================================================================

(deftest agent-10-turn-compression-test
  (testing "10-turn agent simulation with KG compression"
    ;; Test with both backends
    (doseq [[label store-fn]
            [["AtomStore" #(store/create-store)]
             ["Datalevin" #(store/create-store {:backend :datalevin
                                                :db-path (str "/tmp/test-integ-" (System/currentTimeMillis)
                                                              "-" (rand-int 100000))})]]]
      (let [kg (store-fn)]
        (try
          ;; Run all 10 turns
          (let [results (mapv #(simulate-turn kg %) simulated-turns)
                last-result (last results)
                compressed-messages (:messages last-result)
                compressed-tokens (->> compressed-messages
                                       (map :content)
                                       (map str)
                                       (map context/estimate-tokens)
                                       (reduce +))
                raw-tokens (estimate-raw-tokens simulated-turns)
                ratio (if (pos? compressed-tokens)
                        (double (/ raw-tokens compressed-tokens))
                        0.0)
                stats (store/store-stats kg)]

            ;; Print compression report
            (println)
            (println (str "=== AGENT COMPRESSED CONTEXT (" label ") ==="))
            (doseq [msg compressed-messages]
              (println (str "[" (:role msg) "] "
                            (subs (:content msg) 0 (min 200 (count (:content msg))))
                            (when (> (count (:content msg)) 200) "..."))))
            (println (str "Compressed: " compressed-tokens " tokens"))
            (println (str "Raw would be: ~" raw-tokens " tokens"))
            (println (str "Compression ratio: " (format "%.1fx" ratio)))
            (println (str "KG nodes: " (:total-nodes stats)
                          " | edges: " (:total-edges stats)
                          " | turns compressed: " (:turns-compressed stats)))
            (println (str "=== END ==="))
            (println)

            ;; Assertions
            (is (< compressed-tokens 5000)
                (str label ": Compressed tokens should be bounded, got " compressed-tokens))
            (is (vector? compressed-messages)
                (str label ": Should produce message vector"))
            (is (>= (count compressed-messages) 1)
                (str label ": Should have at least 1 message"))
            (is (> ratio 1.0)
                (str label ": Compression ratio should be > 1.0, got " ratio))
            (is (= 10 (:turns-compressed stats))
                (str label ": Should have 10 turns compressed"))
            (is (pos? (:total-nodes stats))
                (str label ": Should have nodes in KG"))

            ;; Verify context contains key sections
            (let [system-content (->> compressed-messages
                                      (filter #(= "system" (:role %)))
                                      (map :content)
                                      (str/join "\n"))]
              (is (str/includes? system-content "File State")
                  (str label ": Context should contain file states"))
              (is (or (str/includes? system-content "Reasoning")
                      (str/includes? system-content "Finding"))
                  (str label ": Context should contain reasoning"))))
          (finally
            (store/close! kg)))))))

(deftest compression-ratio-improves-with-turns
  (testing "Compression ratio improves as more turns are processed"
    (let [kg (store/create-store)
          ratios (atom [])]
      (try
        (doseq [turn-data simulated-turns]
          (let [result (simulate-turn kg turn-data)
                comp-tokens (->> (:messages result)
                                 (map :content) (map str)
                                 (map context/estimate-tokens)
                                 (reduce +))
                raw-tokens (estimate-raw-tokens
                            (take (:turn turn-data) simulated-turns))
                ratio (if (pos? comp-tokens)
                        (double (/ raw-tokens comp-tokens))
                        0.0)]
            (swap! ratios conj ratio)))
        ;; Compression ratio should generally increase over time
        ;; (later turns have more raw content but same compressed budget)
        (let [early-ratio (nth @ratios 2)    ;; turn 3
              late-ratio  (nth @ratios 8)]   ;; turn 9
          (is (> late-ratio early-ratio)
              (str "Late ratio (" late-ratio ") should be > early ratio (" early-ratio ")")))
        (finally
          (store/close! kg))))))
