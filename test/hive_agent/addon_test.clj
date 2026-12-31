(ns hive-agent.addon-test
  "hive-agent.addon: golden over the uninitialized HiveAgentAddon record and its
   tool surface, plus initialize! driven through the addon/*resolve* port so it
   mounts only the effects a test exercises. No with-redefs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-agent.addon :as addon]
            [hive-agent.loop.observe :as observe]
            [hive-agent.resume.sections :as sections]
            [hive-agent.resume.tool :as tool]
            [hive-agent.sixth-sense.otel :as otel]
            [hive-agent.sixth-sense.otel.run :as run]
            [hive-test.golden :refer [deftest-golden]]))

(defn- only-ns
  "A resolver for addon/*resolve* that resolves only the symbols of the
   namespaces named in NSES, nil for every other one."
  [& nses]
  (let [allowed (set nses)]
    (fn [sym] (when (contains? allowed (namespace sym)) (requiring-resolve sym)))))

(deftest resume-sections-get-the-host-ports-while-mounted
  ;; initialize! runs with only the resume effects resolvable, so nothing
  ;; else of the addon is mounted by this test
  (let [seen (atom [])
        spy  {:id :spy :provides {:spy {}}
              :read (fn [ctx] (swap! seen conj (:ports ctx)) {:spy []})}]
    (binding [addon/*resolve* (only-ns "hive-agent.resume.tool")]
      (try
        (let [rec (addon/->addon)]
          (is (:success? (proto/initialize! rec {:ports {:tools/invoke :stub-invoke}})))
          (sections/register-section! spy)
          (tool/handle-resume {"parent" "c:1"})
          (proto/shutdown! rec)
          (sections/register-section! spy)
          (tool/handle-resume {"parent" "c:1"})
          (is (= [{:tools/invoke :stub-invoke} nil] @seen)
              "ctx :ports is the host's after initialize and nil after shutdown"))
        (finally (tool/retract!))))))

(deftest initialize-installs-the-otel-tracer-from-the-config-section
  ;; The production path: initialize! -> run/install-from-config! (0-arity) ->
  ;; run/*config-source*. Deleting the addon's wiring, or a 0-arity that
  ;; loses :enabled?, fails here.
  (binding [addon/*resolve* (only-ns "hive-agent.sixth-sense.otel.run")]
    (try
      (testing "an :enabled? section installs one tracer at initialize!"
        (binding [run/*config-source* (constantly {:enabled? true
                                                   :endpoint "http://127.0.0.1:1/v1/traces"})]
          (let [rec (addon/->addon)
                before (set (observe/observers))]
            (is (:success? (proto/initialize! rec {})))
            (is (true? (get-in (proto/health rec) [:details :otel-tracer])))
            (let [added (remove before (observe/observers))]
              (is (= 1 (count added)) "the tracer is a registered call observer")
              (is (:running? (otel/export-status (first added))))
              (proto/shutdown! rec)
              (is (not-any? (set added) (observe/observers)) "shutdown! uninstalls it")
              (is (false? (:running? (otel/export-status (first added))))
                  "and stops its export worker")))))
      (testing "no section installs nothing"
        (binding [run/*config-source* (constantly nil)]
          (let [rec (addon/->addon)
                before (set (observe/observers))]
            (is (:success? (proto/initialize! rec {})))
            (is (false? (get-in (proto/health rec) [:details :otel-tracer])))
            (is (= before (set (observe/observers))))
            (proto/shutdown! rec))))
      (testing "a :queue-capacity past any int never aborts the mount"
        (binding [run/*config-source* (constantly {:enabled? true
                                                   :endpoint "http://127.0.0.1:1/v1/traces"
                                                   :queue-capacity (inc Integer/MAX_VALUE)})]
          (let [rec (addon/->addon)]
            (is (:success? (proto/initialize! rec {})))
            (is (true? (get-in (proto/health rec) [:details :otel-tracer])))
            (proto/shutdown! rec))))
      (finally (run/uninstall!)))))

(deftest-golden uninitialized-addon
  "test/golden/addon/uninitialized.edn"
  (let [rec (addon/->addon)]
    {:addon-id     (proto/addon-id rec)
     :addon-type   (proto/addon-type rec)
     :capabilities (vec (sort (proto/capabilities rec)))
     :health       (proto/health rec)
     :tool-names   (vec (sort (keep :name (proto/tools rec))))}))

(deftest shutdown-before-initialize-leaves-it-down
  (let [rec (addon/->addon)]
    (is (nil? (proto/shutdown! rec)))
    (is (= {:status :down :details {:reason "not initialized"}} (proto/health rec)))))
