(ns hive-agent.kg.extractor-test
  "Tests for turn extraction into KG nodes."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [hive-agent.kg.extractor :as ext]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- make-tool-call
  "Build an OpenRouter-format tool call."
  [id tool-name args-map]
  {:id       id
   :type     "function"
   :function {:name      tool-name
              :arguments (json/write-str args-map)}})

(defn- make-tool-result
  "Build an OpenRouter-format tool result."
  [call-id content]
  {:role         "tool"
   :tool_call_id call-id
   :content      content})

;; =============================================================================
;; Individual Tool Extraction
;; =============================================================================

(deftest extract-read-file-test
  (testing "read_file produces :file-state node"
    (let [tc     (make-tool-call "c1" "read_file" {:path "/tmp/test.clj"})
          result (make-tool-result "c1" "(ns test.core)\n(defn hello [] \"hi\")")
          node   (ext/extract-tool-node tc result 1)]
      (is (= :file-state (:type node)))
      (is (= 1 (:turn node)))
      (is (= "/tmp/test.clj" (get-in node [:meta :path])))
      (is (clojure.string/includes? (:content node) "File: /tmp/test.clj")))))

(deftest extract-grep-test
  (testing "grep produces :search-result node"
    (let [tc     (make-tool-call "c1" "grep" {:pattern "defn.*hello" :path "/src"})
          result (make-tool-result "c1" "src/core.clj:5:  (defn hello [] ...)")
          node   (ext/extract-tool-node tc result 2)]
      (is (= :search-result (:type node)))
      (is (= "defn.*hello" (get-in node [:meta :pattern])))
      (is (clojure.string/includes? (:content node) "Grep")))))

(deftest extract-glob-test
  (testing "glob_files produces :search-result node"
    (let [tc     (make-tool-call "c1" "glob_files" {:pattern "**/*.clj"})
          result (make-tool-result "c1" "src/a.clj\nsrc/b.clj")
          node   (ext/extract-tool-node tc result 1)]
      (is (= :search-result (:type node)))
      (is (= "glob_files" (get-in node [:meta :tool]))))))

(deftest extract-bash-test
  (testing "bash produces :command-result node"
    (let [tc     (make-tool-call "c1" "bash" {:command "ls -la /tmp"})
          result (make-tool-result "c1" "total 0\ndrwx 2 user user 40 ...")
          node   (ext/extract-tool-node tc result 3)]
      (is (= :command-result (:type node)))
      (is (clojure.string/includes? (:content node) "ls -la /tmp")))))

(deftest extract-file-write-test
  (testing "file_write produces :file-mutation node"
    (let [tc     (make-tool-call "c1" "file_write" {:file_path "/tmp/out.txt"
                                                    :content "hello world"})
          result (make-tool-result "c1" "{\"written\":true,\"path\":\"/tmp/out.txt\"}")
          node   (ext/extract-tool-node tc result 2)]
      (is (= :file-mutation (:type node)))
      (is (= "/tmp/out.txt" (get-in node [:meta :path]))))))

(deftest extract-generic-tool-test
  (testing "Unknown tool produces :tool-result node"
    (let [tc     (make-tool-call "c1" "memory" {:command "query"})
          result (make-tool-result "c1" "{\"count\":5}")
          node   (ext/extract-tool-node tc result 1)]
      (is (= :tool-result (:type node)))
      (is (= "memory" (get-in node [:meta :tool]))))))

;; =============================================================================
;; Reasoning Extraction
;; =============================================================================

(deftest extract-reasoning-node-test
  (testing "Non-empty content produces :reasoning node"
    (let [node (ext/extract-reasoning-node "I found a bug in the auth module." 5)]
      (is (some? node))
      (is (= :reasoning (:type node)))
      (is (= 5 (:turn node)))
      (is (clojure.string/includes? (:content node) "bug in the auth module"))))

  (testing "Empty/blank content returns nil"
    (is (nil? (ext/extract-reasoning-node "" 1)))
    (is (nil? (ext/extract-reasoning-node "   " 1)))
    (is (nil? (ext/extract-reasoning-node nil 1)))))

(deftest extract-reasoning-truncation-test
  (testing "Long content is truncated"
    (let [long-content (apply str (repeat 1000 "word "))
          node (ext/extract-reasoning-node long-content 1)]
      (is (<= (count (:content node)) (+ ext/max-reasoning-chars 3))))))

;; =============================================================================
;; Full Turn Extraction
;; =============================================================================

(deftest extract-turn-with-tools-test
  (testing "Turn with tool calls produces correct nodes"
    (let [response {:content    "I'll read the file and search for the pattern."
                    :tool_calls [(make-tool-call "c1" "read_file" {:path "/src/core.clj"})
                                 (make-tool-call "c2" "grep" {:pattern "defn"})]}
          results  [(make-tool-result "c1" "(ns core)\n(defn main [])")
                    (make-tool-result "c2" "core.clj:2: (defn main ...)")]
          nodes    (ext/extract-turn response results 1)]
      ;; Should have: read_file node + grep node + reasoning node = 3
      (is (= 3 (count nodes)))
      (is (some #(= :file-state (:type %)) nodes))
      (is (some #(= :search-result (:type %)) nodes))
      (is (some #(= :reasoning (:type %)) nodes)))))

(deftest extract-turn-text-only-test
  (testing "Turn with no tool calls produces only reasoning"
    (let [response {:content "Task complete. The implementation is solid."}
          nodes    (ext/extract-turn response [] 5)]
      (is (= 1 (count nodes)))
      (is (= :reasoning (:type (first nodes)))))))

(deftest extract-turn-empty-content-test
  (testing "Turn with tool calls but empty content"
    (let [response {:content    ""
                    :tool_calls [(make-tool-call "c1" "bash" {:command "ls"})]}
          results  [(make-tool-result "c1" "file1\nfile2")]
          nodes    (ext/extract-turn response results 2)]
      ;; Should have: bash node only (no reasoning for empty content)
      (is (= 1 (count nodes)))
      (is (= :command-result (:type (first nodes)))))))
