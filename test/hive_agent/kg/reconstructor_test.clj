(ns hive-agent.kg.reconstructor-test
  "Tests for KG context reconstruction."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.kg.store :as store]
            [hive-agent.kg.reconstructor :as recon]
            [hive-agent.context.core :as context]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- populate-store!
  "Create and populate a store with realistic multi-turn data.
   Returns the store atom."
  []
  (let [s (store/create-store)]
    ;; Turn 1: Read two files
    (store/add-node! s :file-state "File: /src/core.clj (50 lines)\n(ns core)\n(defn main [])" 1
                     {:path "/src/core.clj" :lines 50})
    (store/add-node! s :file-state "File: /src/utils.clj (20 lines)\n(ns utils)\n(defn helper [])" 1
                     {:path "/src/utils.clj" :lines 20})
    (store/add-node! s :reasoning "Found core.clj with main entry point. utils.clj has helper functions." 1)

    ;; Turn 2: Grep + decision
    (store/add-node! s :search-result "Grep 'defn.*auth': 3 matches in auth.clj" 2
                     {:pattern "defn.*auth"})
    (store/add-node! s :reasoning "The auth module has 3 functions. Need to refactor login flow." 2)
    (store/add-node! s :decision "Will refactor login to use JWT instead of sessions." 2)

    ;; Turn 3: Updated file
    (let [old-core (first (store/get-nodes-by-type s :file-state))
          new-id   (store/add-node! s :file-state
                                    "File: /src/core.clj (55 lines)\n(ns core)\n(defn main [& args])"
                                    3 {:path "/src/core.clj" :lines 55})]
      (store/add-edge! s new-id (:id old-core) :supersedes))
    (store/add-node! s :file-mutation "Wrote: /src/auth.clj" 3
                     {:path "/src/auth.clj"})
    (store/add-node! s :reasoning "Updated core.clj to accept args. Created auth module." 3)

    ;; Mark turns as compressed
    (dotimes [_ 3] (store/mark-turn-compressed! s))

    s))

;; =============================================================================
;; Basic Reconstruction
;; =============================================================================

(deftest reconstruct-basic-test
  (testing "Returns non-empty messages vector"
    (let [s    (populate-store!)
          msgs (recon/reconstruct-context s {:task "Refactor auth module"
                                             :turn 4})]
      (is (vector? msgs))
      (is (>= (count msgs) 1))
      ;; Last message should be user with task
      (is (= "user" (:role (last msgs))))
      (is (clojure.string/includes? (:content (last msgs)) "Refactor auth module")))))

(deftest reconstruct-has-system-message-test
  (testing "The system prompt is split into a stable head and a volatile tail"
    (let [s    (populate-store!)
          msgs (recon/reconstruct-context s {:task "test"
                                             :preset-content "You are a helpful agent."
                                             :turn 4})
          sys  (filterv #(= "system" (:role %)) msgs)
          head (:content (first sys))
          tail (:content (second sys))]
      (is (= 2 (count sys)) "one stable block, one volatile block")
      (is (true? (:cache/stable (first sys))))
      (is (nil? (:cache/stable (second sys))))
      ;; The head carries the preset and the task, and nothing that moves.
      (is (clojure.string/includes? head "Instructions"))
      (is (clojure.string/includes? head "TASK"))
      (is (not (clojure.string/includes? head "KG Status")))
      ;; Everything the KG rebuilds sits behind the breakpoint.
      (is (clojure.string/includes? tail "KG Status"))
      (is (clojure.string/includes? tail "File States"))
      (is (clojure.string/includes? tail "Reasoning")))))

(deftest reconstruct-excludes-superseded-test
  (testing "Superseded file states are not in output"
    (let [s    (populate-store!)
          msgs (recon/reconstruct-context s {:task "test" :turn 4})
          sys  (->> msgs
                    (filter #(= "system" (:role %)))
                    (map :content)
                    (clojure.string/join "\n"))]
      ;; core.clj should appear as turn 3 version (55 lines), not turn 1 (50 lines)
      (is (clojure.string/includes? sys "55 lines"))
      ;; utils.clj should still be there (not superseded)
      (is (clojure.string/includes? sys "utils.clj")))))

(deftest the-stable-head-is-byte-identical-across-epochs
  (testing "recompressing the KG rewrites the tail and never the head"
    (let [opts    {:task "test" :preset-content "You are a helpful agent."}
          blocks  (fn [msgs] (mapv :content (filter #(= "system" (:role %)) msgs)))
          early   (blocks (recon/reconstruct-context (populate-store!)
                                                     (assoc opts :turn 4)))
          later   (blocks (recon/reconstruct-context (populate-store!)
                                                     (assoc opts :turn 40)))]
      (is (= (first early) (first later))
          "the cached prefix must not move, or every epoch pays to rewrite it")
      (is (not= (second early) (second later))
          "the turn counter is what makes the tail volatile, and it belongs there"))))

;; =============================================================================
;; Token Budget
;; =============================================================================

(deftest reconstruct-respects-budget-test
  (testing "Reconstructed context stays within token budget"
    (let [s       (populate-store!)
          budget  2000
          msgs    (recon/reconstruct-context s {:task "test"
                                                :token-budget budget
                                                :turn 4})
          total-tokens (->> msgs
                            (map :content)
                            (map str)
                            (map context/estimate-tokens)
                            (reduce +))]
      ;; Should be roughly within budget (allow some overhead for headers)
      ;; The budget is for system message only, user message is extra
      (is (< total-tokens (* budget 1.5))
          (str "Total tokens " total-tokens " exceeds budget " budget " by too much")))))

(deftest reconstruct-constant-size-test
  (testing "Context size stays roughly constant as turns grow"
    (let [s      (store/create-store)
          budget 3000]
      ;; Simulate 15 turns of activity
      (doseq [t (range 1 16)]
        (store/add-node! s :file-state
                         (str "File: /src/file" t ".clj (100 lines)\n"
                              (apply str (repeat 50 (str "line-" t " "))))
                         t {:path (str "/src/file" t ".clj")})
        (store/add-node! s :reasoning
                         (str "Turn " t " analysis: Found interesting patterns in file" t)
                         t)
        (store/add-node! s :search-result
                         (str "Grep 'pattern" t "': 10 matches")
                         t {:pattern (str "pattern" t)})
        (store/mark-turn-compressed! s))

      ;; Reconstruct at different points
      (let [msgs-t5  (recon/reconstruct-context s {:task "test" :token-budget budget :turn 5})
            msgs-t10 (recon/reconstruct-context s {:task "test" :token-budget budget :turn 10})
            msgs-t15 (recon/reconstruct-context s {:task "test" :token-budget budget :turn 15})
            tokens-t5  (->> msgs-t5 (map :content) (map str) (map context/estimate-tokens) (reduce +))
            tokens-t10 (->> msgs-t10 (map :content) (map str) (map context/estimate-tokens) (reduce +))
            tokens-t15 (->> msgs-t15 (map :content) (map str) (map context/estimate-tokens) (reduce +))]
        ;; All should be within 2x of budget (not growing linearly)
        (is (< tokens-t5  (* budget 2)))
        (is (< tokens-t10 (* budget 2)))
        (is (< tokens-t15 (* budget 2)))
        ;; And t15 shouldn't be 3x of t5 (which would indicate linear growth)
        (is (< tokens-t15 (* tokens-t5 3))
            (str "t15 tokens=" tokens-t15 " should not be 3x of t5 tokens=" tokens-t5))))))

;; =============================================================================
;; Empty Store
;; =============================================================================

(deftest reconstruct-empty-store-test
  (testing "Works with empty KG store"
    (let [s    (store/create-store)
          msgs (recon/reconstruct-context s {:task "start fresh" :turn 1})]
      (is (vector? msgs))
      (is (>= (count msgs) 1))
      ;; Should at least have the user message
      (is (= "user" (:role (last msgs))))
      (is (clojure.string/includes? (:content (last msgs)) "start fresh")))))

;; =============================================================================
;; Compression Stats
;; =============================================================================

(deftest compression-stats-test
  (testing "Reports meaningful compression stats"
    (let [;; Simulate raw messages (what v0.2.0 would have)
          raw-msgs [{:role "system" :content (apply str (repeat 500 "x"))}
                    {:role "user" :content "do task"}
                    {:role "assistant" :content (apply str (repeat 300 "y"))}
                    {:role "tool" :content (apply str (repeat 1000 "z"))}
                    {:role "assistant" :content (apply str (repeat 200 "w"))}]
          ;; Simulate compressed messages
          comp-msgs [{:role "system" :content (apply str (repeat 400 "x"))}
                     {:role "user" :content "Continue: do task"}]
          stats     (recon/compression-stats raw-msgs comp-msgs)]
      (is (pos? (:raw-tokens stats)))
      (is (pos? (:compressed-tokens stats)))
      (is (> (:compression-ratio stats) 1.0))
      (is (pos? (:tokens-saved stats))))))
