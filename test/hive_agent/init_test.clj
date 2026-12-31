(ns hive-agent.init-test
  "hive-agent.init and hive-agent.addon: goldens over the IAddon record the
   loader constructs, BEFORE it is initialized. initialize!/init! mount
   schedulers and host bridges and are exercised by the host suites; here the
   record is only constructed and asked about itself."
  (:require [clojure.test :refer [deftest is]]
            [hive-addon.protocol :as proto]
            [hive-agent.addon :as addon]
            [hive-agent.init :as init]
            [hive-test.golden :refer [deftest-golden]]))

(defn- describe
  "A readable projection of an uninitialized addon record."
  [rec]
  {:type         (.getName (class rec))
   :addon-id     (proto/addon-id rec)
   :addon-type   (proto/addon-type rec)
   :capabilities (vec (sort (proto/capabilities rec)))
   :health       (proto/health rec)
   :excluded     (vec (proto/excluded-tools rec))
   :hooks        (proto/hooks rec)
   :schema-exts  (proto/schema-extensions rec)})

(deftest-golden hive-agent-addon-ctor
  "test/golden/init/hive-agent-addon.edn"
  (describe (init/->hive-agent-addon {:ignored :config})))

(deftest ctor-ignores-its-config-and-builds-a-fresh-record
  (let [a (init/->hive-agent-addon {})
        b (init/->hive-agent-addon nil)]
    (is (= (describe a) (describe b)))
    (is (not (identical? (:state a) (:state b))))
    (is (nil? @(:state a)))))

(deftest shutdown-of-an-uninitialized-addon-is-a-no-op
  (let [rec (addon/->addon)]
    (is (nil? (proto/shutdown! rec)))
    (is (= :down (:status (proto/health rec))))))
