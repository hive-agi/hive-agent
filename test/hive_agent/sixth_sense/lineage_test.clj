(ns hive-agent.sixth-sense.lineage-test
  "Receptor `agents` with lineage: a listed agent's whole spawn tree is heard,
   through the pure closure, the ss verbs (stub sense port, no with-redefs)
   and the watch tail."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.lineage :as lineage]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.schema :as schema]
            [hive-agent.sixth-sense.watch :as watch]))

(defn- sense [id agent parent]
  {:sense/id id :sense/class :sense/blocked :sense/agent agent
   :sense/project "p" :sense/parent parent :sense/text id :sense/at 1})

(def tree
  "coord -> ga-flow-walk -> vim-diff-walk -> deep; coord -> other."
  {"ga-flow-walk" "coord" "vim-diff-walk" "ga-flow-walk" "deep" "vim-diff-walk"
   "other" "coord"})

(deftest closure-follows-the-parent-chain
  (is (= #{"ga-flow-walk" "vim-diff-walk" "deep"} (lineage/closure ["ga-flow-walk"] tree)))
  (is (= #{"vim-diff-walk" "deep"} (lineage/closure ["vim-diff-walk"] tree)))
  (testing "a cycle cannot loop the walk"
    (is (= #{"a" "b"} (lineage/closure ["a"] {"a" "b" "b" "a"}))))
  (testing "the depth bound stops the walk"
    (is (= #{"ga-flow-walk" "vim-diff-walk"} (lineage/closure ["ga-flow-walk"] tree 1))))
  (testing "parent chains read from senses and from registry rows"
    (is (= {"c" "p"} (lineage/sense-parents [(sense "1" "c" "p") (sense "2" "x" nil)])))
    (is (= {"c" "p" "d" "c"}
           (lineage/slave-parents [{:slave/id "c" :slave/parent {:slave/id "p"}}
                                   {:slave/id "d" :slave/parent-id "c"}
                                   {:slave/id "e"}])))))

(deftest receptor-agents-admit-the-lineage
  (let [r (lineage/expand (core/->receptor {:agents ["ga-flow-walk"]}) tree)]
    (is (schema/valid-receptor? r))
    (is (core/admits? r (sense "1" "ga-flow-walk" "coord")))
    (is (core/admits? r (sense "2" "deep" "vim-diff-walk")) "grandchild")
    (is (core/admits? r (sense "3" "new-kid" "deep")) "a child spawned after the closure")
    (is (not (core/admits? r (sense "4" "other" "coord"))) "a sibling is not followed"))
  (testing "a receptor without agents is unchanged"
    (is (core/admits? {} (sense "5" "other" "coord")))))

(defn- stub-port
  "A sense port over a fixed log; :parents is the stub registry chain."
  [log parents]
  (let [cursors (atom {})]
    {:drain!   (fn [{:keys [consumer receptor cursor limit]}]
                 ;; cursor is passed through: these tests drain a FRESH
                 ;; consumer (from=oldest sends an explicit 0), so what this
                 ;; port hands over is the retained backlog
                 (let [{c :cursors b :batch} (slog/claim @cursors consumer log
                                                         (core/->receptor receptor)
                                                         limit (or cursor 0))]
                   (reset! cursors c) b))
     :recent   (fn [{:keys [limit receptor]}] (slog/recent log (core/->receptor receptor) (or limit 20)))
     :receptor (constantly nil)
     :parents  (constantly parents)}))

(def senses
  [(sense "s1" "ga-flow-walk" "coord")
   (sense "s2" "vim-diff-walk" "ga-flow-walk")
   (sense "s3" "deep" "vim-diff-walk")
   (sense "s4" "other" "coord")
   (sense "s5" "stranger" "elsewhere")])

(def log (reduce slog/append (slog/empty-log "e") senses))

(defn- ids [resp] (mapv #(get % "id") (get (json/read-str (:text resp)) "senses")))

(deftest ss-drain-with-agents-hears-the-whole-tree
  (let [port (stub-port log tree)]
    (testing "agents with no parent named replaces the caller default scope"
      (is (= ["s1" "s2" "s3"]
             (ids (tool/handle-drain port {:_caller_id "coord" :agents ["ga-flow-walk"]})))))
    (testing "agents as JSON text (stale client schema) decode at the boundary"
      (is (= ["s2" "s3"]
             (ids (tool/handle-recent port {:_caller_id "coord" :agents "[\"vim-diff-walk\"]"})))))
    (testing "a named parent still narrows"
      (is (= ["s3"]
             (ids (tool/handle-recent port {:agents ["ga-flow-walk"] :parent "vim-diff-walk"})))))
    (testing "without agents the caller default is unchanged"
      (is (= ["s1" "s4"] (ids (tool/handle-recent port {:_caller_id "coord"})))))))

(deftest ss-verbs-advertise-agents
  (doseq [v ["drain" "wait" "monitor" "recent" "tune"]]
    (is (some #{"agents"} (:params (first (filter #(= v (:verb %)) tool/verbs)))) v))
  (is (contains? tool/params "agents")))

(deftest ss-monitor-carries-agents-to-the-watch-command
  (let [ans (watch/monitor-answer {:root nil :path "/s.edn" :receptor {:agents ["b" "a"]}})]
    (is (re-find #"--agents 'a,b'" (get ans "command")))
    (is (= ["a" "b"] (get-in ans ["receptor" "agents"]))))
  (is (= #{"a" "b"} (:receptor/agents (:receptor (watch/parse-args ["--agents" "a,b"]))))))

(deftest watch-step-closes-agents-over-the-snapshot
  (let [r (:receptor (watch/parse-args ["--agents" "ga-flow-walk"]))
        {:keys [lines]} (watch/step {:log log} (watch/initial-state true) r)]
    (is (= 3 (count lines)))
    (is (every? #(re-find #"ga-flow-walk|vim-diff-walk|deep" %) lines))))
