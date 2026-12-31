;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.exit-hop-trifecta-test
  "Trifecta (golden + property + mutation) for the headless exit hop:

     run result -> spawn/spawn-event-payload -> builders/headless-spawn-failed
                -> handlers (terminal shout) -> sixth-sense perceive + log

   Measured 2026-10-03 on a live swarm: the builders whitelisted their keys
   and dropped :termination, :killed-by, :error/type, :ling-run-id,
   :parent-id and :project-id. The shout handler then defaulted the ending
   to :error, so a coordinator kill paged the coordinator as \"Loop failed:
   Killed by coordinator\", the run was filed under \"global\", and every
   failed run was heard twice (the loop's own exit shout and the adapter's,
   with no shared run id to collapse on).

   The contract pinned here: one run, at most one sense. A deliberate kill
   is no sense at all; every other ending is exactly one, under the ling's
   real project."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.events.builders :as b]
            [hive-agent.events.handlers :as h]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.sixth-sense.core :as ssc]
            [hive-agent.sixth-sense.log :as slog]))

;; =============================================================================
;; The hop under test
;; =============================================================================

(def ^:private spawn-failed-handler
  "The registered :headless/spawn-failed handler (private in handlers)."
  @#'h/handle-headless-spawn-failed)

(def ^:private original-spawn-failed
  "The real builder, captured before any mutant replaces the var."
  b/headless-spawn-failed)

(defn- shout
  "The :hivemind/shout the handler derives from built event `ev`."
  [ev]
  (select-keys (:hivemind/shout (spawn-failed-handler {} ev))
               [:event-type :data]))

(defn- failed-payload
  "The :spawn/failed payload the adapter builds for `result` and `ids`."
  [result ids]
  (:payload (spawn/spawn-event-payload "ling-1" result ids)))

(def ^:private wave-ids
  {:run-id "wave-1" :parent-id "coordinator:1" :project-id "hive-agent"
   :task-id "task-1" :kanban-task-id "card-1"})

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-killer (gen/elements [:coordinator :session-registry :reaper nil]))

(def gen-error-type (gen/elements [:auth :context-overflow :rate-limit :unknown nil]))

(def gen-failed-result
  "A run result that ends on the :spawn/failed path: a kill, an error, or a
   timeout, with or without the loop's own run id."
  (gen/let [kind   (gen/elements [:kill :error :timeout])
            killer gen-killer
            etype  gen-error-type
            msg    (gen/not-empty gen/string-alphanumeric)
            turns  gen/nat
            run-id (gen/one-of [(gen/return nil) (gen/fmap #(str "run-" %) gen/uuid)])]
    (cond-> (case kind
              :kill    (cond-> {:aborted? true} killer (assoc :killed-by killer))
              :error   (cond-> {:error true :error-message msg} etype (assoc :error/type etype))
              :timeout {:timeout true})
      true   (assoc :turns turns :tool-calls-made turns)
      run-id (assoc :ling-run-id run-id))))

(def gen-ids
  "Wave coordinates, each key present or absent."
  (gen/fmap #(into {} (remove (comp nil? val)) %)
            (gen/hash-map :run-id         (gen/elements [nil "wave-1"])
                          :parent-id      (gen/elements [nil "coordinator:7"])
                          :project-id     (gen/elements [nil "hive-agent" "hive-mcp"])
                          :task-id        (gen/elements [nil "t-1"])
                          :kanban-task-id (gen/elements [nil "k-1"]))))

(def gen-payload
  (gen/fmap (fn [[r ids]] (failed-payload r ids)) (gen/tuple gen-failed-result gen-ids)))

;; =============================================================================
;; Trifecta: builders/headless-spawn-failed through the shout handler
;; =============================================================================

(defn- hop-lossless?
  "The shout derived from built event `ev` names the ending the payload's
   own exit scope names, and keeps the loop's run id and the project."
  [[_ p :as ev]]
  (let [{:keys [event-type data]} (shout ev)]
    (and (contains? p :termination)
         (= event-type (xs/exit-event (xs/exit-scope p)))
         (= (:run-id data) (or (:ling-run-id p) (:run-id p)))
         (= (:project-id data) (:project-id p))
         (= (:parent-id data) (:parent-id p)))))

(defn- whitelisting-builder
  "The builder as it was before 2026-10-03: a closed key list."
  [payload]
  (let [[id p] (original-spawn-failed payload)]
    [id (select-keys p [:event/id :event/context :agent-id :turns :tool-calls
                        :result :error-message :task-id :run-id])]))

(defn- dropping
  "A mutant builder that loses key `k` on the way."
  [k]
  (fn [payload] (original-spawn-failed (dissoc payload k))))

(deftrifecta headless-spawn-failed-hop
  hive-agent.events.builders/headless-spawn-failed
  {:golden-path "test/golden/exit-hop-shout.edn"
   :cases       {:coordinator-kill (failed-payload {:aborted? true :killed-by :coordinator
                                                    :turns 2 :ling-run-id "run-A"} wave-ids)
                 :eviction         (failed-payload {:aborted? true :killed-by :session-registry
                                                    :ling-run-id "run-B"} wave-ids)
                 :auth-error       (failed-payload {:error true :error/type :auth
                                                    :error-message "401 token revoked"
                                                    :turns 1 :ling-run-id "run-C"} wave-ids)
                 :context-death    (failed-payload {:error true :error/type :context-overflow
                                                    :error-message "prompt too long"
                                                    :turns 40 :ling-run-id "run-D"} wave-ids)
                 :timeout          (failed-payload {:timeout true :turns 9 :ling-run-id "run-E"}
                                                   wave-ids)
                 :no-loop-run-id   (failed-payload {:error true :error-message "handler error"}
                                                   wave-ids)}
   :xf          shout
   :gen         gen-payload
   :pred        hop-lossless?
   :num-tests   300
   :mutations   [["whitelisting builder (pre-fix)" whitelisting-builder]
                 ["drops :termination"             (dropping :termination)]
                 ["drops :killed-by"               (dropping :killed-by)]
                 ["drops :ling-run-id"             (dropping :ling-run-id)]
                 ["drops :project-id"              (dropping :project-id)]
                 ["drops :error/type"              (dropping :error/type)]]})

;; =============================================================================
;; One run, at most one sense
;; =============================================================================

(defn- loop-exit-shout
  "The bb loop's own terminal shout for `result`: the same exit-signal
   projection, under the loop's run id."
  [result ids]
  (let [exit (merge (xs/routing-scope ids)
                    {:termination (xs/result->termination result)
                     :error/type  (:error/type result)
                     :killed-by   (:killed-by result)
                     :error       (:error-message result)
                     :run-id      (:ling-run-id result)})
        {:keys [event-type data]} (xs/exit-signal exit)]
    {:agent-id "ling-1" :event-type event-type :message "bb-ling exit" :data data}))

(defn- adapter-shout
  "The headless adapter's terminal shout for `result`, through the builder
   VAR so a broken builder is what this sees."
  [result ids]
  (assoc (shout (b/headless-spawn-failed (failed-payload result ids)))
         :agent-id "ling-1" :message "adapter exit"))

(defn- senses-logged
  "How many senses one run leaves in a fresh log after both emit paths."
  [result ids]
  (let [senses (keep #(ssc/perceive % ssc/open-receptor)
                     [(loop-exit-shout result ids) (adapter-shout result ids)])]
    (count (:entries (reduce slog/append (slog/empty-log "epoch") senses)))))

(defspec one-run-at-most-one-sense 300
  (prop/for-all [result (gen/fmap #(assoc % :ling-run-id (or (:ling-run-id %) "run-x"))
                                  gen-failed-result)
                 ids    gen-ids]
    (let [n (senses-logged result ids)]
      (if (xs/deliberate-kill? {:termination (xs/result->termination result)
                                :killed-by   (:killed-by result)})
        (zero? n)
        (= 1 n)))))

(deftest live-incident-regressions
  (testing "a coordinator kill is no sense (the killer already knows)"
    (is (zero? (senses-logged {:aborted? true :killed-by :coordinator :ling-run-id "r1"}
                              wave-ids))))
  (testing "an auth failure is heard once, under the ling's project"
    (let [result {:error true :error/type :auth :error-message "401" :ling-run-id "r2"}
          sense  (ssc/perceive (adapter-shout result wave-ids) ssc/open-receptor)]
      (is (= 1 (senses-logged result wave-ids)))
      (is (= "hive-agent" (:sense/project sense)))
      (is (= :sense/error (:sense/class sense)))))
  (testing "an eviction is an error sense naming :evicted"
    (let [s (adapter-shout {:aborted? true :killed-by :session-registry :ling-run-id "r3"}
                           wave-ids)]
      (is (= :error (:event-type s)))
      (is (= :evicted (get-in s [:data :error/type]))))))

(deftest synthetic-adapter-failures-name-their-type-in-the-sense-detail
  (doseq [[kind error-type] [[:dispatch :dispatch-failed]
                             [:monitor :monitor-failed]]]
    (testing (name kind)
      (let [payload (failed-payload {:error true :error/type error-type
                                     :error-message "handler error"}
                                    wave-ids)
            exit    (adapter-shout {:error true :error/type error-type
                                    :error-message "handler error"} wave-ids)
            sense   (ssc/perceive exit ssc/open-receptor)]
        (is (= error-type (:error/type payload)))
        (is (= error-type (get-in exit [:data :error/type])))
        (is (= error-type (get-in sense [:sense/detail :error/type])))
        (is (= (name error-type) (get-in (ssc/sense->wire sense) ["detail" "error-type"])))))))
