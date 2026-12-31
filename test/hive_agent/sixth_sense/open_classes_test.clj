;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.open-classes-test
  "Every class a snapshot holds can be selected. The class set is open
   (schema/SenseClass): the hive-tmux pane watcher shouts context-high,
   pane-idle, pane-waiting, goal-ended and tmux-job, classes the built-in
   registry does not know. The advertised `classes` param must not close the
   set to the built-ins, and the watcher
   must print such a sense when its receptor names the class."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.watch :as watch]))

(def pane-watcher-classes
  ["context-high" "pane-idle" "pane-waiting" "goal-ended" "tmux-job"])

(defn- sense [n cls]
  {:sense/id (str "s" n) :sense/class (keyword "sense" cls) :sense/agent "tmux:pane"
   :sense/project "bookstore" :sense/parent "coordinator:206051"
   :sense/text (str cls " " n) :sense/at (* 1000 n)})

(deftest the-classes-param-is-not-a-closed-enum
  (let [spec (get tool/param-specs "classes")]
    (is (nil? (get-in spec [:items :enum]))
        "an enum of the built-ins refuses every class another emitter registers")
    (testing "the description still names the built-ins and the pane-watcher classes"
      (doseq [c (concat ["ask" "completed" "never-started"] pane-watcher-classes)]
        (is (re-find (re-pattern (str "\\b" c "\\b")) (:description spec)) c)))))

(deftest every-pane-watcher-class-is-printed-by-the-watch
  (doseq [c pane-watcher-classes]
    (let [log  (reduce slog/append (slog/empty-log "ep")
                       [(sense 1 "tmux-job") (sense 2 c) (sense 3 "completed")])
          {:keys [receptor]} (watch/parse-args ["--parent" "coordinator:206051"
                                                "--classes" (str "tmux-job," c)])
          {:keys [lines]} (watch/step {:log log} (watch/initial-state true) receptor)]
      (is (some #(re-find (re-pattern (str " " c " ")) %) lines) c))))
