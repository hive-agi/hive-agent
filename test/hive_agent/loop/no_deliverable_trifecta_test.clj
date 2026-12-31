;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.no-deliverable-trifecta-test
  "Trifecta for SS-SILENT-SUCCESS (B): a kanban-linked run that completes
   with zero commits ahead of its base and a clean tree delivered nothing,
   and its completed sense carries :suspect :no-deliverable.

   Pinned: the pure verdict hive-agent.loop.delivery/no-deliverable, and
   the boundary delivery-evidence/attach through a stub port, then the
   builder VAR and the shout handler."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.events.builders :as b]
            [hive-agent.events.handlers :as h]
            [hive-agent.loop.delivery :as delivery]
            [hive-agent.loop.delivery-evidence :as dev]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.state :as state]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.detail :as detail]))

(def gen-evidence
  (gen/one-of [(gen/return nil)
               (gen/hash-map :branch (gen/elements ["feat/x" "main"])
                             :commits-ahead (gen/elements [0 0 1 3])
                             :dirty? gen/boolean)]))

(def gen-facts
  (gen/hash-map :termination    (gen/elements [:completed nil "completed" :max-turns :error])
                :kanban-task-id (gen/elements [nil "card-1"])
                :evidence       gen-evidence))

(defn- expected [{:keys [termination kanban-task-id evidence]}]
  (when (and (contains? #{:completed nil "completed"} termination)
             (some? kanban-task-id)
             (= 0 (:commits-ahead evidence))
             (false? (:dirty? evidence)))
    {:suspect :no-deliverable}))

(def ^:private clean-0 {:branch "feat/x" :commits-ahead 0 :dirty? false})

(deftrifecta no-deliverable-classifier
  hive-agent.loop.delivery/no-deliverable
  {:golden-path "test/golden/ss-no-deliverable.edn"
   :cases       {:kanban-clean-zero    {:termination :completed :kanban-task-id "c" :evidence clean-0}
                 :kanban-committed     {:termination :completed :kanban-task-id "c"
                                        :evidence (assoc clean-0 :commits-ahead 2)}
                 :kanban-dirty         {:termination :completed :kanban-task-id "c"
                                        :evidence (assoc clean-0 :dirty? true)}
                 :worktrees-committed  {:termination :completed :kanban-task-id "c"
                                        :evidence [clean-0 (assoc clean-0 :commits-ahead 2)]}
                 :worktrees-clean      {:termination :completed :kanban-task-id "c"
                                        :evidence [clean-0 clean-0]}
                 :no-kanban            {:termination :completed :evidence clean-0}
                 :unknown-evidence     {:termination :completed :kanban-task-id "c" :evidence nil}
                 :truncated            {:termination :max-turns :kanban-task-id "c" :evidence clean-0}
                 :json-completed       {:termination "completed" :kanban-task-id "c" :evidence clean-0}}
   :gen         gen-facts
   :pred        (fn [v] (or (nil? v) (= {:suspect :no-deliverable} v)))
   :num-tests   300
   :mutations   [["always-nil"          (fn [_] nil)]
                 ["ignores-kanban"      (fn [f] (delivery/no-deliverable (assoc f :kanban-task-id "k")))]
                 ["ignores-dirty"       (fn [f] (delivery/no-deliverable
                                                 (update f :evidence #(some-> % (assoc :dirty? false)))))]
                 ["ignores-commits"     (fn [f] (delivery/no-deliverable
                                                 (update f :evidence #(some-> % (assoc :commits-ahead 0)))))]
                 ["ignores-termination" (fn [f] (delivery/no-deliverable (assoc f :termination :completed)))]]})

(defspec no-deliverable-matches-spelled-out-verdict 300
  (prop/for-all [facts gen-facts]
    (= (expected facts) (delivery/no-deliverable facts))))

;; =============================================================================
;; Boundary: stub port -> attach -> builder var -> handler shout
;; =============================================================================

(defn- stub [ev] (reify dev/IDeliveryEvidence (evidence [_ _] ev)))

(defn- throwing [] (reify dev/IDeliveryEvidence (evidence [_ _] (throw (ex-info "git gone" {})))))

(def ^:private completed-handler @#'h/handle-headless-spawn-completed)

(def ^:private payload
  {:agent-id "ling-1" :turns 2 :tool-calls 3 :result {:result "ok"} :termination :completed
   :run-id "w" :ling-run-id "r" :project-id "hive-agent" :kanban-task-id "card-1"})

(defn- shout-data [p]
  (:data (:hivemind/shout (completed-handler {} (b/headless-spawn-completed p)))))

(deftest attach-through-the-hop
  (testing "kanban run, clean, 0 ahead: suspect + evidence reach the shout"
    (let [d (shout-data (dev/attach (stub clean-0) "/w" payload))]
      (is (= :no-deliverable (:suspect d)))
      (is (= (assoc clean-0 :dir "/w") (:evidence d)))))
  (testing "commits ahead: evidence, no suspect"
    (let [d (shout-data (dev/attach (stub (assoc clean-0 :commits-ahead 1)) "/w" payload))]
      (is (nil? (:suspect d)))
      (is (= 1 (get-in d [:evidence :commits-ahead])))))
  (testing "no kanban task: the port is never read, no verdict"
    (let [p (dissoc payload :kanban-task-id)]
      (is (= p (dev/attach (throwing) "/w" p)))))
  (testing "a failing port is unknown evidence, never a suspect"
    (is (= payload (dev/attach (throwing) "/w" payload)))))

(declare sense-of)

(deftest worktree-evidence-through-the-hop
  (let [calls (atom [])
        port (reify dev/IDeliveryEvidence
               (evidence [_ dir]
                 (swap! calls conj dir)
                 (case dir
                   "/main" (assoc clean-0 :commits-ahead 0)
                   "/worktree" (assoc clean-0 :commits-ahead 2)
                   nil)))]
    (testing "recorded worktree supersedes clean spawn cwd"
      (let [p (dev/attach port "/main" payload ["/worktree"])]
        (is (= ["/worktree"] @calls))
        (is (nil? (:suspect p)))
        (is (= "/worktree" (get-in p [:evidence :dir])))
        (is (= 2 (get-in p [:evidence :commits-ahead])))))
    (testing "without recorded dirs the spawn cwd remains the default"
      (reset! calls [])
      (let [p (dev/attach port "/main" payload)]
        (is (= ["/main"] @calls))
        (is (= :no-deliverable (:suspect p)))
        (is (= "/main" (get-in p [:evidence :dir])))))
    (testing "several recorded dirs: any delivered tree defeats suspicion"
      (reset! calls [])
      (let [p (dev/attach port "/main" payload ["/main" "/worktree"])]
        (is (nil? (:suspect p)))
        (is (= #{"/main" "/worktree"} (set (map :dir (:evidence p)))))
        (is (= #{"/main" "/worktree"} (set (map :dir (get-in (sense-of p) [:sense/detail :evidence])))))))))

(defn- sense-of
  "The completed sense the sense log stores for the handler's shout of `p`."
  [p]
  (let [shout (:hivemind/shout (completed-handler {} (b/headless-spawn-completed p)))
        sense (core/perceive classes/default-registry core/open-receptor shout 0)]
    (second (peek (:entries (state/hear (slog/empty-log "e") shout sense nil))))))

(deftest no-deliverable-reaches-the-sense
  (testing "the stored completion keeps its class, carries suspect + evidence, says SUSPECT"
    (let [s (sense-of (dev/attach (stub clean-0) "/w" payload))]
      (is (= :sense/completed (:sense/class s)))
      (is (= :no-deliverable (get-in s [:sense/detail :suspect])))
      (is (= (assoc clean-0 :dir "/w") (get-in s [:sense/detail :evidence])))
      (is (.startsWith ^String (:sense/text s) "SUSPECT no-deliverable: "))
      (is (= {"dir" "/w" "branch" "feat/x" "commits-ahead" 0 "dirty?" false}
             (get (detail/->wire (detail/fields) (:sense/detail s)) "evidence")))))
  (testing "a delivered run: evidence, no suspect, plain text"
    (let [s (sense-of (dev/attach (stub (assoc clean-0 :commits-ahead 2)) "/w" payload))]
      (is (nil? (get-in s [:sense/detail :suspect])))
      (is (= 2 (get-in s [:sense/detail :evidence :commits-ahead])))
      (is (not (.startsWith ^String (str (:sense/text s)) "SUSPECT"))))))
