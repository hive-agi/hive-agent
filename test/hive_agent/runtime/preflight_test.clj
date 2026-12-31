(ns hive-agent.runtime.preflight-test
  "Configured subscription paths must exist; a missing one is refused by name.
   The filesystem is a port: every test injects `exists?` as a stub."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.ports.run-control :as run]
            [hive-agent.runtime.kimi-driver :as kimi-driver]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.preflight :as preflight]
            [hive-agent.runtime.rpc-driver :as rpc-driver]))

(def kimi-paths
  {:binary "/native/kimi" :profile "/private/profile" :workspace "/project"
   :home "/home/operator" :oauth "/native/oauth" :credentials "/native/credentials"
   :workspace-mode :read-only :region :global})

(defn present
  "Stub existence port: only the paths in `xs` exist."
  [& xs]
  (set xs))

(def all-but-workspace
  (apply present (vals (dissoc kimi-paths :workspace :workspace-mode :region))))

;; --------------------------------------------------------------------- pure

(deftest missing-paths-names-every-absent-path
  (is (= [] (preflight/missing-paths kimi-paths (constantly true))))
  (is (= [{:key :workspace :path "/project"}]
         (preflight/missing-paths kimi-paths all-but-workspace)))
  (testing "sorted by key, every absent path listed"
    (is (= [{:key :binary :path "/native/kimi"} {:key :workspace :path "/project"}]
           (preflight/missing-paths kimi-paths
                                    (disj all-but-workspace "/native/kimi")))))
  (testing "non-string values (mode, region) are not paths"
    (is (= [] (preflight/missing-paths {:workspace-mode :read-write :region :global}
                                       (constantly false))))))

(deftest refusal-is-a-named-err-result
  (is (nil? (preflight/refusal :kimi [])))
  (let [err (preflight/refusal :kimi [{:key :workspace :path "/project"}])]
    (is (= :runtime/missing-path (:error err)))
    (is (= :kimi (:provider err)))
    (is (= [{:key :workspace :path "/project"}] (:missing err)))
    (is (str/includes? (:message err) "/project"))))

(deftest require-paths-throws-naming-the-path
  (is (nil? (preflight/require-paths! :kimi kimi-paths (constantly true))))
  (let [e (try (preflight/require-paths! :kimi kimi-paths all-but-workspace) nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :runtime/missing-path (:error (ex-data e))))
    (is (str/includes? (ex-message e) "/project"))))

(deftest submit-check-reevaluates-the-port-each-time
  (let [exists (atom (conj all-but-workspace "/project"))
        check (preflight/submit-check :kimi kimi-paths #(contains? @exists %))]
    (is (nil? (check)))
    (swap! exists disj "/project")
    (is (= :runtime/missing-path (:error (check))))))

;; ------------------------------------------------------------------- submit

(defrecord RecordingRuntimes [launches]
  rpc-driver/IRpcRuntimeFactory
  (open-runtime! [_ _callbacks]
    (swap! launches inc)
    (throw (ex-info "must not launch" {}))))

(deftest submit-refuses-a-missing-workspace-before-launch
  (let [launches (atom 0)
        stores (atom 0)
        driver (kimi-driver/driver (->RecordingRuntimes launches))
        control (native/control :kimi driver
                                (fn [_] (swap! stores inc) {:error :no-store})
                                nil
                                (preflight/submit-check :kimi kimi-paths all-but-workspace))
        reply (run/submit! control {:run/adapter :kimi :run/agent-id "owned" :run/task "hello"})]
    (is (= :runtime/missing-path (:error reply)))
    (is (= [{:key :workspace :path "/project"}] (:missing reply)))
    (is (str/includes? (:message reply) "/project"))
    (testing "nothing was claimed, allocated or launched"
      (is (zero? @launches))
      (is (zero? @stores))
      (is (= {} @(:runs control))))))

(deftest a-passing-preflight-admits-the-run
  (let [control (native/control :kimi (kimi-driver/driver (->RecordingRuntimes (atom 0)))
                                (fn [_] {:error :no-store}) nil (constantly nil))]
    (is (contains? (run/submit! control {:run/adapter :kimi :run/agent-id "owned"
                                         :run/task "hello"})
                   :ok))))
