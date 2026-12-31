(ns hive-agent.router.overlay-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.router.overlay :as sut]))

(def member-a
  {:provider "prov-a" :model "model-a" :weight 1})

(def member-b
  {:provider "prov-b" :model "model-b" :weight 1})

(def member-f
  {:provider "prov-f" :model "model-f" :weight 1})

(def config
  "Explicit test config: no assertion depends on defaults.edn model names.
   Every pool but :cheap is single-membered, so choices are deterministic
   without relying on :rand. [:router :tier-overrides-model] is left out on
   purpose so the shipped default (#{}, explicit model wins) applies."
  {:router {:pools       {:cheap    [member-a member-b]
                          :mid      [{:provider "prov-m" :model "model-m" :weight 1}]
                          :frontier [member-f]}
            :work-classes {:grunt :cheap
                           :plan  :frontier}
            :tiers       {:cheap    :grunt
                          :frontier :plan}
            :strategies  {:cheap    :health-aware
                          :mid      :round-robin
                          :frontier :round-robin}}})

(deftest explicit-model-gives-nil
  (is (nil? (sut/route config {} {:work-class :grunt :model "mine"}))
      "an explicit non-blank model always wins")
  (is (some? (sut/route config {} {:work-class :grunt :model "   "}))
      "a blank model does not count as an explicit choice"))

(deftest explicit-model-wins-by-default
  (testing "with no [:router :tier-overrides-model] configured, no tier reroutes a named model"
    (is (nil? (sut/route config {} {:tier :cheap :model "mine"}))
        "tier cheap with a caller-named model has no opinion")
    (is (nil? (sut/route config {} {:tier "cheap" :model "mine"}))
        "the tier given as a string behaves the same")
    (is (= :cheap (:pool (sut/route config {} {:tier :cheap})))
        "tier cheap still routes when no model is named"))
  (testing "an operator may opt a tier back in through config"
    (let [cfg (assoc-in config [:router :tier-overrides-model] #{:cheap})]
      (is (= :cheap (:pool (sut/route cfg {} {:tier :cheap :model "mine"})))
          "a tier in :tier-overrides-model routes even when a model is named")
      (is (nil? (sut/route cfg {} {:tier :frontier :model "mine"}))
          "a tier outside the configured set still lets the model win"))))

(deftest no-work-class-and-no-tier-gives-nil
  (is (nil? (sut/route config {} {})))
  (is (nil? (sut/route config {} {:provider "prov-a"}))
      "a provider alone is no work class and no tier"))

(deftest unknown-tier-gives-nil
  (is (nil? (sut/route config {} {:tier :no-such-tier}))
      "an unknown tier is not a known tier, so no opinion"))

(deftest tier-cheap-resolves-to-cheap-pool
  (let [choice (sut/route config {:unhealthy #{["prov-a" "model-a"]}}
                          {:tier :cheap})]
    (is (= :cheap (:pool choice)))
    (is (= :grunt (:work-class choice))
        "tier :cheap maps to work class :grunt")
    (is (contains? #{["prov-a" "model-a"] ["prov-b" "model-b"]}
                   [(:provider choice) (:model choice)])
        "the chosen member belongs to the cheap pool")
    (is (= ["prov-b" "model-b"] [(:provider choice) (:model choice)])
        "the unhealthy member is skipped")))

(deftest tier-as-string-is-accepted
  (is (= :frontier (:pool (sut/route config {} {:tier "frontier"})))
      "tiers may arrive as strings from the tool boundary"))

(deftest explicit-work-class-wins-over-tier
  (is (= :frontier (:pool (sut/route config {} {:work-class :plan :tier :cheap})))
      ":work-class takes precedence over :tier"))

(deftest unknown-work-class-goes-to-frontier
  (let [choice (sut/route config {} {:work-class :no-such-class})]
    (is (= :frontier (:pool choice)))
    (is (= :no-such-class (:work-class choice))
        "the requested work class is reported, the pool falls back")
    (is (= {:provider "prov-f" :model "model-f"}
           (select-keys choice [:provider :model])))))

(deftest unhealthy-member-is-not-chosen
  (testing "health-aware strategy skips the unhealthy member"
    (is (= {:provider "prov-b" :model "model-b"}
           (select-keys (sut/route config {:unhealthy #{["prov-a" "model-a"]}}
                                   {:work-class :grunt})
                        [:provider :model]))))
  (testing "round-robin honours the unhealthy set too"
    (let [cfg (assoc-in config [:router :pools :frontier] [member-a member-f])]
      (is (= {:provider "prov-f" :model "model-f"}
             (select-keys (sut/route cfg {:unhealthy #{["prov-a" "model-a"]}
                                          :cursor 0}
                                     {:work-class :plan})
                          [:provider :model])))))
  (testing "no healthy member means no choice"
    (is (nil? (sut/route (assoc-in config [:router :pools :frontier] [member-a])
                         {:unhealthy #{["prov-a" "model-a"]}}
                         {:work-class :plan})))))

(deftest strategy-falls-back-to-frontier-strategy
  (let [cfg (update config :router dissoc :strategies)]
    (is (= :round-robin (:strategy (sut/route cfg {} {:work-class :plan})))
        "with no :strategies configured, the default :frontier strategy applies")))

(deftest overlay-replaces-model-and-provider
  (let [f    (sut/overlay-fn (constantly config)
                             (constantly {:unhealthy #{["prov-a" "model-a"]}}))
        opts {:model "old-model" :provider "old-prov" :tier :cheap :task "t"}
        out  (f opts {:request {:tier "cheap"}})]
    (is (= "model-b" (:model out)))
    (is (= "prov-b" (:provider out)))
    (is (= "t" (:task out)) "other opts keys are untouched")
    (is (= {:provider   "prov-b"
            :model      "model-b"
            :pool       :cheap
            :strategy   :health-aware
            :work-class :grunt}
           (:router/choice out))
        "the routing answer rides under :router/choice")))

(deftest overlay-reads-tier-from-the-request-map
  (let [f   (sut/overlay-fn (constantly config) (constantly {}))
        out (f {:task "t"} {:request {:tier "frontier"}})]
    (is (= "model-f" (:model out))
        "opts carry no :tier, so spawn-ctx :request supplies it")))

(deftest overlay-returns-opts-unchanged-when-route-has-no-opinion
  (let [f    (sut/overlay-fn (constantly config) (constantly {}))
        opts {:model "core-default" :provider "core-prov" :task "t"}]
    (is (identical? opts (f opts {:request {:model "mine" :tier "frontier"}}))
        "a model named in the original request wins")
    (is (identical? opts (f opts {:request {:model "mine" :tier "cheap"}}))
        "explicit model wins on tier cheap too: the default :tier-overrides-model is empty")
    (is (= "model-f" (:model (f opts {:request {:tier "frontier"}})))
        "the model core already resolved onto opts is not an explicit choice")
    (let [bare {:task "t"}]
      (is (identical? bare (f bare {:request {}}))
          "no work class and no tier leaves opts alone"))))

(deftest overlay-never-throws
  (let [opts {:tier :cheap :task "t"}]
    (is (identical? opts ((sut/overlay-fn (fn [] (throw (ex-info "boom" {})))
                                          (constantly {}))
                          opts {}))
        "a throwing config-fn leaves opts unchanged")
    (is (identical? opts ((sut/overlay-fn (constantly config)
                                          (fn [] (throw (ex-info "boom" {}))))
                          opts {}))
        "a throwing ctx-fn leaves opts unchanged")
    (is (map? ((sut/overlay-fn (constantly nil) (constantly nil)) opts {}))
        "a nil config and nil ctx still answer a map without throwing")))
