;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.ended-blocked-trifecta-test
  "Trifecta (golden + property + mutation) for SS-SILENT-SUCCESS (A):
   a run whose last attention signal (:blocked or :ask) went unanswered and
   that then exits `completed` is a SUSPECT completion.

   Live case 2026-10-03: ling swarm-cancel-tree shouted :blocked with a
   question, exited ~1 s later, and the coordinator heard
   \"completed variant=completed\". The class stays :sense/completed (the
   run did end normally); the sense gains :detail {:suspect :ended-blocked}
   and a \"SUSPECT ended-blocked: \" text prefix, so ss recent / drain show it.

   Two layers are pinned:
     1. the pure classifier hive-agent.loop.delivery/ended-blocked;
     2. the hop: ling shouts -> builders (through their VARS) -> handlers
        terminal shout -> sixth-sense state/hear -> the sense ss recent reads."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.events.builders :as b]
            [hive-agent.events.handlers :as h]
            [hive-agent.loop.delivery :as delivery]
            [hive-agent.sixth-sense.core :as ssc]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.state :as state]
            [hive-agent.sixth-sense.suspect :as suspect]
            [hive-agent.sixth-sense.collect :as collect]))

;; =============================================================================
;; 1. The pure classifier
;; =============================================================================

(def gen-termination
  (gen/elements [:completed nil "completed" :max-turns :error :aborted :budget]))

(def gen-attention
  (gen/one-of
   [(gen/return nil)
    (gen/hash-map :class     (gen/elements [:sense/blocked :sense/ask :sense/completed
                                            :sense/error :sense/truncated])
                  :answered? gen/boolean)]))

(def gen-facts (gen/hash-map :termination gen-termination :attention gen-attention))

(defn- expected
  "The verdict spelled out independently of the implementation."
  [{:keys [termination attention]}]
  (when (and (contains? #{:completed nil "completed"} termination)
             (contains? #{:sense/blocked :sense/ask} (:class attention))
             (not (:answered? attention)))
    {:suspect :ended-blocked}))

(deftrifecta ended-blocked-classifier
  hive-agent.loop.delivery/ended-blocked
  {:golden-path "test/golden/ss-ended-blocked.edn"
   :cases       {:blocked-unanswered  {:termination :completed
                                       :attention {:class :sense/blocked :answered? false}}
                 :ask-unanswered      {:termination nil
                                       :attention {:class :sense/ask :answered? false}}
                 :json-completed      {:termination "completed"
                                       :attention {:class :sense/blocked}}
                 :blocked-answered    {:termination :completed
                                       :attention {:class :sense/blocked :answered? true}}
                 :ask-answered        {:termination :completed
                                       :attention {:class :sense/ask :answered? true}}
                 :no-attention        {:termination :completed :attention nil}
                 :truncated-blocked   {:termination :max-turns
                                       :attention {:class :sense/blocked :answered? false}}
                 :error-blocked       {:termination :error
                                       :attention {:class :sense/blocked :answered? false}}}
   :gen         gen-facts
   :pred        (fn [v] (or (nil? v) (= {:suspect :ended-blocked} v)))
   :num-tests   300
   :mutations   [["always-nil"         (fn [_] nil)]
                 ["ignores-answered"   (fn [{:keys [termination attention]}]
                                         (when (and (#{:completed nil "completed"} termination)
                                                    (#{:sense/blocked :sense/ask} (:class attention)))
                                           {:suspect :ended-blocked}))]
                 ["ignores-termination" (fn [{:keys [attention]}]
                                          (when (and (#{:sense/blocked :sense/ask} (:class attention))
                                                     (not (:answered? attention)))
                                            {:suspect :ended-blocked}))]
                 ["blocked-only"       (fn [{:keys [termination attention]}]
                                         (when (and (#{:completed nil "completed"} termination)
                                                    (= :sense/blocked (:class attention))
                                                    (not (:answered? attention)))
                                           {:suspect :ended-blocked}))]]})

(defspec ended-blocked-matches-spelled-out-verdict 300
  (prop/for-all [facts gen-facts]
    (= (expected facts) (delivery/ended-blocked facts))))

;; =============================================================================
;; 2. The hop: shouts -> builders (vars) -> handlers -> sixth-sense
;; =============================================================================

(def ^:private completed-handler @#'h/handle-headless-spawn-completed)

(defn- adapter-completed-shout
  "The adapter's terminal :completed shout for a run, built through the
   builder VAR so a broken builder is what this sees."
  [payload]
  (let [ev (b/headless-spawn-completed payload)]
    (:hivemind/shout (completed-handler {} ev))))

(def ^:private run-payload
  {:agent-id "ling-1" :turns 3 :tool-calls 4 :result {:result "done"}
   :run-id "wave-1" :ling-run-id "run-1" :project-id "hive-agent"
   :parent-id "coordinator:1" :kanban-task-id "card-1"})

(defn- blocked-shout [agent]
  {:agent-id agent :event-type :blocked :message "which repo owns kill?"
   :data {:reason :question :project-id "hive-agent"} :timestamp 1})

(defn- hear-all
  "The log after hearing `shouts` in order, as state/sense! would build it."
  [shouts]
  (reduce (fn [log shout]
            (let [sense (ssc/perceive shout ssc/open-receptor)]
              (state/hear log shout sense nil)))
          (slog/empty-log "epoch")
          shouts))

(defn- completion-of [log]
  (some #(when (= :sense/completed (:sense/class %)) %) (map second (:entries log))))

(deftest hop-ended-blocked
  (testing "blocked, then completed: the completion is suspect, class unchanged"
    (let [c (completion-of (hear-all [(blocked-shout "ling-1")
                                      (adapter-completed-shout run-payload)]))]
      (is (= :sense/completed (:sense/class c)))
      (is (= :ended-blocked (get-in c [:sense/detail :suspect])))
      (is (re-find #"^SUSPECT ended-blocked: " (:sense/text c)))
      (is (= "ended-blocked" (get-in (ssc/sense->wire c) ["detail" "suspect"])))))
  (testing "blocked, progress (resolved), completed: not suspect"
    (let [c (completion-of (hear-all [(blocked-shout "ling-1")
                                      {:agent-id "ling-1" :event-type :progress :message "ok"}
                                      (adapter-completed-shout run-payload)]))]
      (is (nil? (get-in c [:sense/detail :suspect])))))
  (testing "a coordinator reply marks the blocker answered"
    (let [log (-> (hear-all [(blocked-shout "ling-1")])
                  (suspect/mark-to-answered "ling-1"))
          s   (adapter-completed-shout run-payload)
          c   (completion-of (state/hear log s (ssc/perceive s ssc/open-receptor) nil))]
      (is (nil? (get-in c [:sense/detail :suspect])))))
  (testing "another agent's blocker does not taint this completion"
    (let [c (completion-of (hear-all [(blocked-shout "ling-2")
                                      (adapter-completed-shout run-payload)]))]
      (is (nil? (get-in c [:sense/detail :suspect])))))
  (testing "a shout-carried :suspect survives builder -> handler -> perceive"
    (let [s (adapter-completed-shout (assoc run-payload :suspect :no-deliverable
                                            :evidence {:commits-ahead 0 :dirty? false}))
          c (completion-of (hear-all [s]))]
      (is (= :no-deliverable (get-in s [:data :suspect])))
      (is (= {:commits-ahead 0 :dirty? false} (get-in s [:data :evidence])))
      (is (= :no-deliverable (get-in c [:sense/detail :suspect])))))
  (testing "both: an unanswered question wins the :suspect slot"
    (let [s (adapter-completed-shout (assoc run-payload :suspect :no-deliverable))
          c (completion-of (hear-all [(blocked-shout "ling-1") s]))]
      (is (= :ended-blocked (get-in c [:sense/detail :suspect]))))))

(defn- plea-shout
  "The shout of a plea open in the host ask table."
  [agent]
  (collect/ask->shout "ask-1" {:agent-id agent :question "more turns?" :parent-id "coordinator:1"
                               :request {:turns 5 :plea-id "plea-1"}} 1))

(defn- answered-asks [log]
  (keep #(when (= :sense/ask (:sense/class %)) (true? (get-in % [:sense/detail :answered])))
        (map second (:entries log))))

(deftest a-plea-blocks-nobody
  (testing "the ling works on: its progress answers no plea"
    (is (= [false] (answered-asks (hear-all [(plea-shout "ling-1")
                                             {:agent-id "ling-1" :event-type :progress :message "turn 4"}])))))
  (testing "a completion under an open plea is not suspect"
    (is (nil? (get-in (completion-of (hear-all [(plea-shout "ling-1") (adapter-completed-shout run-payload)]))
                      [:sense/detail :suspect]))))
  (testing "a blocker behind the plea still counts"
    (is (= :ended-blocked
           (get-in (completion-of (hear-all [(blocked-shout "ling-1") (plea-shout "ling-1")
                                             (adapter-completed-shout run-payload)]))
                   [:sense/detail :suspect]))))
  (testing "the reply marks it, by the ask it answered"
    (is (= [true] (answered-asks (suspect/mark-to-answered (hear-all [(plea-shout "ling-1")]) "ask-1")))))
  (testing "so does the host telling a supervisor the answer"
    (is (= [true] (answered-asks (hear-all [(plea-shout "ling-1")
                                            {:agent-id "ling-1" :event-type :progress :deliberate? true
                                             :message "ling-1 asked, human answered: yes"
                                             :data {:ask-id "ask-1"}}]))))))

(deftest hop-sees-a-builder-that-drops-the-suspect
  (testing "a builder losing :suspect is caught through the var"
    (let [orig b/headless-spawn-completed]
      (with-redefs [b/headless-spawn-completed (fn [p] (orig (dissoc p :suspect)))]
        (is (nil? (get-in (adapter-completed-shout (assoc run-payload :suspect :no-deliverable))
                          [:data :suspect])))))))
