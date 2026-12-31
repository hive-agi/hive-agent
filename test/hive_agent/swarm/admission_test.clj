(ns hive-agent.swarm.admission-test
  "GUARD-ROUTE-PIN: hive-agent's own spawn
   paths ask the host's spawn admission. The cheap pool never picks a refused
   member; a ling-wave with a refused member starts nothing. Stubbed admission,
   no host, no real spawn."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.router.extension :as ext]
            [hive-agent.router.overlay :as overlay]
            [hive-agent.swarm.admission :as adm]))

(defn- pin [{:keys [provider model]}]
  (when-not (= ["venice" "deepseek-v4-1-flash-1214"] [(some-> provider name) model])
    {:message (str "off policy " (name provider) ":" model)}))

(def pool-config
  {:router {:pools {:cheap [{:provider "venice" :model "deepseek-v4-flash" :weight 3}
                            {:provider "venice" :model "deepseek-v4-1-flash-1214" :weight 1}]}}})

(deftest refusal-contract
  (is (nil? (adm/refusal {:provider "x" :model "y"} nil)) "no admission admits")
  (is (nil? (adm/refusal {:provider "venice" :model "deepseek-v4-1-flash-1214"} pin)))
  (let [r (adm/refusal {:provider "venice" :model "deepseek-v4-flash"} pin)]
    (is (:refused r))
    (is (= "deepseek-v4-flash" (:model r))))
  (is (:refused (adm/refusal {:provider "p" :model "m"} (fn [_] (throw (ex-info "x" {})))))
      "a throwing admission refuses"))

(deftest the-cheap-pool-never-picks-a-refused-member
  (binding [ext/*config-fn* (constantly pool-config)
            adm/*admission* (constantly pin)]
    (ext/reset-state!)
    (dotimes [_ 20]
      (let [opts ((overlay/overlay-fn ext/*config-fn* #(ext/strategy-ctx 0))
                  {:model "host" :provider "host"} {:request {:tier "cheap"}})]
        (is (= ["venice" "deepseek-v4-1-flash-1214"] [(:provider opts) (:model opts)]))))))

(deftest a-pool-of-only-refused-members-leaves-the-host-route
  (binding [ext/*config-fn* (constantly {:router {:pools {:cheap [{:provider "venice" :model "deepseek-v4-flash" :weight 1}]}}})
            adm/*admission* (constantly pin)]
    (let [opts (ext/spawn-overlay {:model "deepseek-v4-1-flash-1214" :provider "venice"}
                                  {:request {:tier "cheap"}})]
      (is (nil? (:router/choice opts)))
      (is (= "deepseek-v4-1-flash-1214" (:model opts))))))

(deftest the-key-is-read-from-the-host-port-not-copied
  (is (= 'hive-mcp.extensions.spawn-admission/ext-key adm/host-admission-port))
  (with-redefs [requiring-resolve (fn [sym] (when (= sym adm/host-admission-port)
                                              (atom :host/admission-key)))]
    (is (= :host/admission-key (adm/ext-key)) "whatever the host port names"))
  (with-redefs [requiring-resolve (fn [_] (throw (java.io.FileNotFoundException. "no host")))]
    (is (nil? (adm/ext-key)) "no host, no key")
    (is (nil? (adm/host-admission)) "no host admits everything")))

(deftest refused-members-asks-once-per-distinct-pair
  (let [calls (atom 0)
        admit (fn [r] (swap! calls inc) (pin r))]
    (is (= #{["venice" "deepseek-v4-flash"]}
           (adm/refused-members [{:provider "venice" :model "deepseek-v4-flash" :weight 3}
                                 {:provider "venice" :model "deepseek-v4-flash" :weight 1}
                                 {:provider "venice" :model "deepseek-v4-1-flash-1214"}]
                                admit)))
    (is (= 2 @calls))))

(deftest wave-refusals-name-each-refused-member
  (let [rs (adm/wave-refusals [{:provider "venice" :model "deepseek-v4-1-flash-1214"}
                               {:provider "venice" :model "deepseek-v4-flash"}] pin)]
    (is (= [1] (map :member rs)))
    (is (re-find #"deepseek-v4-flash" (adm/wave-refusal-message rs))))
  (is (empty? (adm/wave-refusals [{:provider "venice" :model "deepseek-v4-1-flash-1214"}] pin))))
