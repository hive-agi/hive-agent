;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.arm-trifecta-test
  "Trifecta (golden + property + mutation) for arm/arm, the caller id ->
   arm hint a spawn response carries. Boundary checks follow: the ling-wave
   dispatch response and the `:block/sixth-sense` emitter the host renders
   on core `agent spawn` / `batch-spawn` responses.

   Why: a coordinator that spawned lings was never told to listen for them,
   so it either never drained or drained unscoped (236K chars measured
   2026-10-03). The hint must name THAT caller, or nothing at all."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.sixth-sense.arm :as arm]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-agent.swarm.mcp-tool :as mt]
            [hive-spi.addon.headless :as headless]
            [hive-agent.addon]))

(def gen-session
  (gen/fmap #(str "s" %) (gen/not-empty gen/string-alphanumeric)))

(def gen-known-caller
  "A caller id the hint must name: a session-bearing coordinator lane
   (optionally project-suffixed) or a ling / agent id."
  (gen/one-of
   [(gen/fmap #(str "coordinator:" %) gen-session)
    (gen/fmap (fn [[s p]] (str "coordinator:" s "-" p))
              (gen/tuple gen-session (gen/elements ["hive" "hive-agent"])))
    (gen/fmap #(str "ling-" %) (gen/not-empty gen/string-alphanumeric))]))

(defn- armed?
  "The output names one caller as :parent, and the hint names that same
   caller in both its tune and its drain."
  [out]
  (let [{:keys [hint parent]} out]
    (and (map? out)
         (string? parent)
         (not (str/blank? parent))
         (str/includes? hint (str "ss tune parent=" parent ","))
         (str/includes? hint (str "ss drain parent=" parent " ")))))

(deftrifecta spawn-arm
  hive-agent.sixth-sense.arm/arm
  {:golden-path "test/golden/ss-spawn-arm.edn"
   :cases       {:nil              nil
                 :blank            "  "
                 :bare-lane        "coordinator"
                 :project-lane     "coordinator-hive"
                 :session-lane     "coordinator:33787"
                 :session-project  "coordinator:33787-hive"
                 :ling             "ling-swarm-42"
                 :padded           "  coordinator:515727 "}
   :gen         gen-known-caller
   :pred        armed?
   :num-tests   300
   :mutations   [["always unknown"         (constantly nil)]
                 ["generic lane in hint"   (fn [id] (when (arm/caller-id id)
                                                      {:hint (arm/hint "coordinator")
                                                       :parent (arm/caller-id id)}))]
                 ["no parent key"          (fn [id] (some-> (arm/arm id) (dissoc :parent)))]
                 ["tune without drain"     (fn [id] (some-> (arm/arm id)
                                                            (assoc :hint (str "run swarm ss tune parent="
                                                                              (arm/caller-id id)))))]
                 ["sessionless lane armed" (fn [id] (let [s (some-> id str str/trim)]
                                                      (when-not (str/blank? s)
                                                        {:hint (arm/hint s) :parent s})))]]})

(defspec unknown-callers-get-no-hint 200
  (prop/for-all [id (gen/one-of [(gen/return nil)
                                 (gen/fmap #(apply str %) (gen/vector (gen/elements [\space \tab]) 0 4))
                                 (gen/elements ["coordinator" "coordinator-hive" "coordinator-hive-agent"])])]
    (nil? (arm/arm id))))

;; =============================================================================
;; Boundary: the spawn responses carry it
;; =============================================================================

(deftest spawn-block-rides-only-spawn-calls-by-a-known-caller
  (testing "core `agent spawn` and `swarm agent batch-spawn` (cues as task-signal splits them)"
    (is (= {:hint (arm/hint "coordinator:33787") :parent "coordinator:33787"}
           (edn/read-string (arm/spawn-block {:tool-name "agent" :cues #{"spawn"}
                                              :caller-id "coordinator:33787"}))))
    (is (some? (arm/spawn-block {:tool-name "swarm" :cues #{"agent" "batch-spawn" "batch" "spawn"}
                                 :caller-id "coordinator:33787"}))))
  (testing "no block when the caller is unknown, or the call is not a spawn"
    (is (nil? (arm/spawn-block {:tool-name "agent" :cues #{"spawn"} :caller-id "coordinator"})))
    (is (nil? (arm/spawn-block {:tool-name "agent" :cues #{"spawn"} :caller-id nil})))
    (is (nil? (arm/spawn-block {:tool-name "agent" :cues #{"status"} :caller-id "coordinator:1"})))
    (is (nil? (arm/spawn-block {:tool-name "memory" :cues #{"spawn"} :caller-id "coordinator:1"})))))

(deftest addon-registers-the-spawn-block-with-the-host
  (is (some #(= ['hive-agent.sixth-sense.arm/spawn-block :block/sixth-sense] %)
            @#'hive-agent.addon/extension-specs)))

(defn- recording-backend []
  (reify headless/IHeadlessBackend
    (headless-spawn! [_ ctx _opts] {:spawned true :id (:id ctx)})
    (headless-dispatch! [_ _ctx _task-opts] {:dispatched true})))

(deftest ling-wave-dispatch-response-carries-the-arm-hint
  (let [wave (lw/->ling-wave (recording-backend))]
    (try
      (mt/set-wave! wave)
      (with-redefs [lw/host-register-member! (fn [_store ling-id _] ling-id)]
        (let [call (fn [caller]
                     (edn/read-string
                      (:text (mt/handle-dispatch
                              (cond-> {:task "job" :strategy "replicate"
                                       :providers [{"provider" "venice" "model" "m"}]}
                                caller (assoc :_caller_id caller))))))]
          (testing "the caller that launched the wave is named"
            (is (= {:hint (arm/hint "coordinator:1269206") :parent "coordinator:1269206"}
                   (:sixth-sense (call "coordinator:1269206")))))
          (testing "omitted when the caller is unknown"
            (is (not (contains? (call nil) :sixth-sense))))))
      (finally
        (mt/set-wave! nil)
        (lw/dispose! wave)))))
