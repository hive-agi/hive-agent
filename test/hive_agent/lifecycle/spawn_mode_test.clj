(ns hive-agent.lifecycle.spawn-mode-test
  "hive-agent.lifecycle.spawn-mode: golden over register!/unregister! against
   the host's spawn-mode registry (hive-mcp is on the test classpath)."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.lifecycle.spawn-mode :as spawn-mode]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden spawn-mode-registration
  "test/golden/lifecycle/spawn-mode.edn"
  {:register     (spawn-mode/register!)
   :reregister   (spawn-mode/register!)
   :unregister   (spawn-mode/unregister!)
   :unregister-2 (spawn-mode/unregister!)})

(deftest both-verbs-answer-the-mode-keyword-or-nil
  (is (contains? #{:hive-agent nil} (spawn-mode/register!)))
  (is (contains? #{:hive-agent nil} (spawn-mode/unregister!))))
