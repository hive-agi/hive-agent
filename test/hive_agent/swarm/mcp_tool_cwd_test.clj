(ns hive-agent.swarm.mcp-tool-cwd-test
  "A member's working directory must survive the MCP projection all the way to
   the backend spawn ctx. Before this was pinned, `normalize-provider` rebuilt
   each provider map from four named keys and dropped :cwd, so every member of
   a wave ran its tools in the host's cwd no matter what the caller asked for."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-agent.swarm.mcp-tool :as mt]
            [hive-agent.swarm.planner :as planner]
            [hive-spi.addon.headless :as headless]
            [hive-agent.swarm.wave-params :as wp]))

(def ^:private normalize-provider wp/normalize-provider)

;; =============================================================================
;; Projection: normalize-provider
;; =============================================================================

(deftest cwd-is-carried-for-string-and-keyword-keys
  (is (= {:provider :venice :model "m" :cwd "/w/a"}
         (normalize-provider {"provider" "venice" "model" "m" "cwd" "/w/a"})))
  (is (= {:provider :venice :cwd "/w/b"}
         (normalize-provider {:provider :venice :cwd "/w/b"}))))

(deftest absent-cwd-adds-no-key
  (is (not (contains? (normalize-provider {"provider" "venice"}) :cwd))))

(deftest token-budget-is-carried-for-snake-and-kebab-keys
  (is (= 1800
         (:token-budget
          (normalize-provider {"provider" "venice" "token_budget" "1800"}))))
  (is (= 2400
         (:token-budget
          (normalize-provider {:provider :venice :token-budget 2400}))))
  (is (not (contains? (normalize-provider {:provider :venice}) :token-budget))))

(deftest cheap-tier-withholds-model-selection
  (is (= {:provider :venice :tier :cheap}
         (normalize-provider {:provider :venice :tier "cheap"
                              :model "frontier-model"})))
  (is (= {:provider :venice :tier :frontier :model "frontier-model"}
         (normalize-provider {:provider :venice :tier :frontier
                              :model "frontier-model"})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"tier must be cheap or frontier"
                        (normalize-provider {:provider :venice :tier "unknown"}))))

(def ^:private gen-path
  (gen/fmap #(str "/" (apply str %)) (gen/vector gen/char-alphanumeric 1 12)))

(def ^:private gen-provider-spec
  (gen/let [k-style (gen/elements [:kw :str])
            cwd     (gen/one-of [(gen/return nil) gen-path])
            model   (gen/one-of [(gen/return nil) (gen/elements ["deepseek-v4-flash" "kimi-k2-7-code"])])
            count   (gen/one-of [(gen/return nil) (gen/choose 1 4)])]
    (let [m (cond-> {:provider "venice"}
              cwd   (assoc :cwd cwd)
              model (assoc :model model)
              count (assoc :count count))]
      (if (= :str k-style)
        (into {} (map (fn [[k v]] [(name k) v])) m)
        m))))

(defspec cwd-survives-projection-iff-given 200
  (prop/for-all [p gen-provider-spec]
    (let [given (or (get p :cwd) (get p "cwd"))
          out   (normalize-provider p)]
      (if given
        (= given (:cwd out))
        (not (contains? out :cwd))))))

(deftest member-timeout-reaches-the-wave-spec
  (let [spec (wp/wave-spec-from-params {:task "t" :providers [{"provider" "venice"}]
                                        :member_timeout_ms 1800000})]
    (is (= 1800000 (:member-timeout-ms spec))))
  (is (not (contains? (wp/wave-spec-from-params {:task "t" :providers [{"provider" "venice"}]})
                      :member-timeout-ms))))

(defspec planner-carries-cwd-onto-every-expanded-member 100
  (prop/for-all [ps (gen/vector gen-provider-spec 1 4)]
    (let [normalized (mapv normalize-provider ps)
          members    (planner/plan-ling-wave {:task "t" :providers normalized
                                              :strategy :wave/replicate})
          expected   (mapcat (fn [p] (repeat (or (:count p) 1) (:cwd p))) normalized)]
      (= (vec expected) (mapv :cwd members)))))

;; =============================================================================
;; End to end: MCP dispatch -> ling-wave launch -> backend spawn ctx
;; =============================================================================

(defn- recording-backend
  "IHeadlessBackend that records every spawn ctx. launch! only spawns and
   dispatches, so no other method is reached."
  [spawned]
  (reify headless/IHeadlessBackend
    (headless-spawn! [_ ctx _opts] (swap! spawned conj ctx) {:spawned true :id (:id ctx)})
    (headless-dispatch! [_ _ctx _task-opts] {:dispatched true})))

(deftest dispatch-hands-each-member-its-own-cwd
  (let [spawned (atom [])
        wave    (lw/->ling-wave (recording-backend spawned))]
    (try
      (mt/set-wave! wave)
      (let [resp (mt/handle-dispatch
                  {:tasks     ["job a" "job b"]
                   :strategy  "zip"
                   :providers [{"provider" "venice" "model" "deepseek-v4-flash" "cwd" "/work/a"}
                               {"provider" "venice" "model" "deepseek-v4-flash" "cwd" "/work/b"}]})
            body (edn/read-string (:text resp))]
        (testing "the dispatch itself succeeds"
          (is (not (:isError resp)))
          (is (= 2 (:size body))))
        (testing "each spawn ctx carries the cwd of the provider spec it was zipped with"
          (is (= ["/work/a" "/work/b"] (mapv :cwd @spawned)))))
      (finally
        (mt/set-wave! nil)
        (lw/dispose! wave)))))

(deftest token-budget-reaches-each-backend-spawn-ctx
  (let [spawned (atom [])
        wave    (lw/->ling-wave (recording-backend spawned))]
    (try
      (mt/set-wave! wave)
      (let [resp (mt/handle-dispatch
                  {:task        "job"
                   :strategy    "replicate"
                   :token_budget "1400"
                   :providers   [{"provider" "venice"}
                                 {"provider" "venice" "token_budget" "900"}]})]
        (is (not (:isError resp)))
        (is (= [1400 900] (mapv :token-budget @spawned))))
      (finally
        (mt/set-wave! nil)
        (lw/dispose! wave)))))

(deftest caller-id-reaches-the-wave-spec-as-spawner
  (is (= "coordinator:1269206"
         (:spawner (wp/wave-spec-from-params {:task "t" :providers [{"provider" "venice"}]
                                              :_caller_id "coordinator:1269206"}))))
  (is (not (contains? (wp/wave-spec-from-params {:task "t" :providers [{"provider" "venice"}]})
                      :spawner)))
  (is (not (contains? (wp/wave-spec-from-params {:task "t" :providers [{"provider" "venice"}]
                                                 :_caller_id ""})
                      :spawner))))

(deftest dispatch-registers-each-member-under-the-caller-that-launched-it
  (testing "measured 2026-09-14: wave members had no slave row, so every shout
            they made was root-level and reached every coordinator window"
    (let [spawned    (atom [])
          registered (atom [])
          wave       (lw/->ling-wave (recording-backend spawned))]
      (try
        (mt/set-wave! wave)
        (with-redefs [lw/host-register-member! (fn [_store ling-id attrs]
                                                 (swap! registered conj [ling-id attrs])
                                                 ling-id)]
          (let [resp (mt/handle-dispatch
                      {:task       "job"
                       :strategy   "replicate"
                       :providers  [{"provider" "venice" "model" "m" "cwd" "/work/a" "count" 2}]
                       :_caller_id "coordinator:1269206"})
                member-ids  (set (map :id @spawned))
                member-rows (filter #(member-ids (first %)) @registered)]
            (is (not (:isError resp)))
            (is (= 3 (count @registered)) "one row per member plus the wave root")
            (is (= (mapv :id @spawned) (mapv first member-rows))
                "registered under the same ids the backend spawned")
            ;; The wave root AND every member name the caller: sixth-sense matches
            ;; parent exactly, so this is what keeps their shouts reaching it.
            (is (every? #(= "coordinator:1269206" (:parent (second %))) @registered))
            (is (every? #(= "/work/a" (:cwd (second %))) member-rows))
            (is (every? #(= :working (:status (second %))) @registered))))
        (testing "a dispatch with no caller files its members under the wave root, never root-level"
          (reset! registered [])
          (reset! spawned [])
          (with-redefs [lw/host-register-member! (fn [_store ling-id attrs]
                                                   (swap! registered conj [ling-id attrs])
                                                   ling-id)]
            (mt/handle-dispatch {:task "job" :strategy "replicate"
                                 :providers [{"provider" "venice" "model" "m"}]})
            (let [member-ids (set (map :id @spawned))
                  [root-id root-attrs] (first (remove #(member-ids (first %)) @registered))]
              (is (nil? (:parent root-attrs)) "the wave root has no caller to name")
              (is (seq member-ids))
              (is (every? #(= root-id (:parent (second %)))
                          (filter #(member-ids (first %)) @registered))))))
        (finally
          (mt/set-wave! nil)
          (lw/dispose! wave))))))
